import pytest

from lizard import FileAnalyzer, get_extensions
from lizard_languages.plsql import PLSQLReader

OPEN_IF = 'if ready then stop;\nif urgent then notify; end if;\nend if;'


def test_if_after_a_statement_is_nested_in_the_if_around_it():
    source = '''
create or replace package body xml_util as

  function get_tag_value(p_text in varchar2, p_tag in varchar2) return varchar2 as
    l_value varchar2(32767);
    l_begin pls_integer;
    l_end   pls_integer;
  begin
    l_begin := instr(p_text, '<' || p_tag || '>');

    if l_begin > 0 then
      l_begin := l_begin + length('<' || p_tag || '>');
      l_end := instr(p_text, '</' || p_tag || '>');

      -- if tag not found, get rest of string
      if l_end = 0 then
        l_end := length(p_text);
      else
        l_end := l_end - 1;
      end if;

      l_value := substr(p_text, l_begin, l_end - l_begin + 1);
    else
      l_value := null;
    end if;

    return l_value;
  end get_tag_value;

  procedure log_tag(p_text in varchar2) as
  begin
    if p_text is not null then
      log(get_tag_value(p_text, 'tag'));
    end if;
  end log_tag;

end xml_util;
/
'''

    assert nesting_by_function(source) == {'get_tag_value': (2, 2), 'log_tag': (1, 1)}


@pytest.mark.parametrize('statements, expected', [
    ('IF ready THEN start_job;\nIf urgent Then notify; End If; END IF;', 2),
    ('if ready then stop;\nif urgent then notify;\nif late then warn; end if; end if; end if;', 3),
    ('if ready then stop; elsif waiting then start_job;\nif urgent then notify; end if; end if;', 2),
    ('if ready then stop; else\nif urgent then notify; end if; end if;', 2),
    ('loop\nif ready then stop; end if; end loop;\nif ready then stop;\nif urgent then notify; end if; end if;', 2),
    ('begin\nif ready then stop;\nif urgent then notify; end if; end if; end;', 2),
    ("if ready then stop; -- don't stop if urgent\nif urgent then notify; end if; end if;", 2),
    ('if ready then stop; /* if urgent */\nif urgent then notify; end if; end if;', 2),
    ('if ready then for job in jobs loop while busy loop stop; end loop; end loop; end if;', 3),
    ('if ready then stop; end if;\nif urgent then notify; end if;', 1),
    ('if ready then stop; end if;\nif late then warn; elsif urgent then notify; end if;', 1),
])
def test_an_if_stays_open_until_its_end_if(statements, expected):
    assert nesting_of(statements) == (expected, expected)


@pytest.mark.parametrize('statement', [
    "log(replace(name, 'a') || q'[don't]')", 'id := a / b * (c - d) + e ** 2',
    'late := a != b or c ^= d or e <> f or g <= h', 'id := cast(job as jobs.id%type)',
    'job := cast(job as jobs%rowtype)', 'late := jobs%found or jobs%notfound or jobs%isopen or jobs%rowcount = 1',
    'id := sql%bulk_rowcount(1) + sql%bulk_exceptions.count', 'ids(id).name := job_type(name => null)',
    "log(case when late then 'late' else 'ok' end_name)", 'q := 1',
])
def test_plain_package_code_keeps_the_level(statement):
    assert nesting_of(OPEN_IF + '\n' + statement + ';') == (2, 2)


@pytest.mark.parametrize('statement', [
    '&finish', '&&finish', '&finish..stop', 'id := &finish', 'insert into &&owner..jobs values (1)',
    '%finish', '$finish', '*finish', '-finish', '<finish', '=finish', '(finish)', '<<finish', '/finish',
    *(f'id := job {symbol}finish' for symbol in '^~!?@\\}|[]`:_%$'),
    "text := '&finish'", "text := q'&quote.x'", "text := q'^quote.x'", "text := nq'^quote.x'",
    'stop; -- &finish\nstop', 'stop /* &finish */',
])
def test_a_symbol_that_can_stand_for_other_text_adds_no_level(statement):
    """SQL*Plus replaces &finish, or the symbol that SET DEFINE selects. The text can be an END IF."""
    assert nesting_of('if ready then\n' + statement + ';\nif urgent then notify; end if;\nend if;')[1] == 1


def test_an_open_brace_adds_only_its_own_level():
    statements = """
if ready then
  id := job {finish;
  if urgent then notify;
    if late then warn;
      if busy then stop; end if;
    end if;
  end if;
end if;"""

    assert nesting_of(statements) == (2, 2)


@pytest.mark.parametrize('symbol', ['&', '%', ':', '*', '<<'])
def test_an_if_after_other_code_on_its_line_adds_no_level(symbol):
    """SQL*Plus can put -- in place of the first name, which hides the rest of the line."""
    statements = '''
if ready then stop; end if;
exception
''' + symbol + '''trace when no_data_found then if late then warn; if urgent then
notify; end if; end if; raise;
when others then raise;'''

    assert nesting_of(statements) == (1, 1)


@pytest.mark.parametrize('before, after', [
    ("define trace = '--'\n", ''),
    ('set define *\n', ''),
    ("REM don't\nset define *\nREM can't\n", ''),
    ('@settings.sql\n', ''),
    ('begin null; end;\n/\nset define *\n', ''),
    ('create table jobs(id number);\nset define *\n', ''),
    ('create or replace view jobs as select 1 id from dual;\nset define *\n', ''),
    ("create or replace editionable view jobs as select 1 id from dual;\ndefine trace = '--'\n", ''),
    ('create package jobs as end;\n/\nset define *\n', ''),
    ('', 'set define *\n'),
])
def test_a_file_with_other_sql_plus_commands_gets_no_level(before, after):
    source = before + in_package(OPEN_IF) + after

    assert nesting_by_function(source)['run_jobs'] == (1, 1)


@pytest.mark.parametrize('header', [
    'CREATE PACKAGE BODY', '-- the jobs\n\ncreate or replace package body',
    'create or replace package jobs as end;\n/\ncreate package body',
])
def test_a_file_with_only_packages_gets_a_level(header):
    source = in_package(OPEN_IF).replace('create package body', header)

    nesting = nesting_by_function(source + source.replace('run_jobs', 'run_more'))

    assert nesting == {'run_jobs': (2, 2), 'run_more': (2, 2)}


NESTED_IFS = ';\nif urgent then notify;\nif late then warn; end if; end if; stop'


@pytest.mark.parametrize('statements', [
    # The tokenizer ends these strings, names and comments too early or too late.
    "path := '\\'; log('" + NESTED_IFS + "'); log('stop'); -- can't\nstop;\nif ready then stop; end if;",
    "path := '" + NESTED_IFS + "\\';\nif ready then stop; end if;",
    "if ready then path := '\\'; end if; path := 'b';\nif urgent then null; end if;",
    'select 1 as "x\\", 2 as "' + NESTED_IFS + '" into a, b from dual;\nif ready then stop; end if;',
    "path := '\n" + NESTED_IFS + " -- \\'\n;\nif ready then stop; end if;",
    'if ready then id := job.obj#; end if;\nstop;\nif urgent then notify; end if; end_if;',
    'if ready then stop; end if; id := 5//*\n' + NESTED_IFS + ';\n*/1;',
    # An IF or END_IF that is a name, a part of a name or a directive.
    'if ready then stop;\nif urgent then notify; end if; end if; end_if;',
    'if ready then stop;\nif$count := 1; end_if$count := 1; end if;',
    'if ready then stop; id := job.if; stop; id := job.end_if; end if;',
    'if ready then stop; id := job.\nif; stop; id := job.end_if; end if;',
    'if ready then stop; $if test $then notify; end if; $else warn; end if; $end',
    'if ready then stop;\n$if test $then\nend if;\n$else\nend if;\n$end\n'
    '$if test $then\nif late then\n$else\nif urgent then\n$end\nstop; end if;',
])
def test_code_in_doubt_adds_no_level(statements):
    assert nesting_of(statements) == (1, 1)


@pytest.mark.parametrize('filename, expected', [
    ('jobs.pkb', 2), ('JOBS.PKB', 2), ('jobs.sql', 1), ('jobs.pkb.sql', 1), ('jobs.pks', 1),
])
def test_only_a_package_body_file_gets_a_level(filename, expected):
    """A .sql file can be in another dialect."""
    assert nesting_of(OPEN_IF, filename) == (expected, expected)


def test_each_function_has_its_own_open_ifs():
    source = '''
create package body jobs as
  procedure run_all is
    procedure run_one is
    begin
      if ready then
        start_job;
        if urgent then notify; end if;
      end if;
    end;
  begin
    if ready then run_one; end if;
  end;
end jobs;
/
'''

    assert nesting_by_function(source) == {'run_one': (2, 2), 'run_all': (1, 1)}


def test_code_after_a_case_expression_adds_no_level_to_the_enclosing_function():
    """The END of the CASE ends run_one, so the code after it counts for run_all."""
    source = '''
create package body jobs as
  procedure run_all is
    procedure run_one is
    begin
      id := case when ready then 1 end;
      if ready then
        start_job;
        if urgent then notify; end if;
      end if;
    end;
  begin
    if ready then run_one; end if;
  end;
end jobs;
/
'''

    assert nesting_by_function(source)['run_all'] == (1, 1)


def test_a_reader_without_a_context_still_merges_end_if():
    assert list(PLSQLReader(None).preprocess(['END', ' ', 'IF'])) == ['END_IF']


@pytest.mark.parametrize('extensions, expected', [([], (0, 0)), (['nd'], (2, 0)), (['ns'], (0, 2))])
def test_only_the_metrics_of_the_loaded_extensions_change(extensions, expected):
    analyzer = FileAnalyzer(get_extensions(extensions))

    function = analyzer.analyze_source_code('jobs.pkb', in_package(OPEN_IF)).function_list[0]

    assert (function.max_nesting_depth, getattr(function, 'max_nested_structures', 0)) == expected


def nesting_of(statements, filename='jobs.pkb'):
    return nesting_by_function(in_package(statements), filename)['run_jobs']


def in_package(statements):
    return ('create package body jobs as\nprocedure run_jobs is\nbegin\n' + statements
            + '\nend;\nend jobs;\n/\n')


def nesting_by_function(source, filename='jobs.pkb'):
    analyzer = FileAnalyzer(get_extensions(['nd', 'ns']))
    return {function.name: (function.max_nesting_depth, function.max_nested_structures)
            for function in analyzer.analyze_source_code(filename, source).function_list
            if function.name != '*global*'}
