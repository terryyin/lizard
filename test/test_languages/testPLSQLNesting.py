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
    l_begin:=instr(p_text, '<' || p_tag || '>');

    if l_begin > 0 then
      l_begin:=l_begin + length('<' || p_tag || '>');
      l_end:=instr(p_text, '</' || p_tag || '>');

      -- if tag not found, get rest of string
      if l_end = 0 then
        l_end:=length(p_text);
      else
        l_end:=l_end - 1;
      end if;

      l_value:=substr(p_text, l_begin, l_end - l_begin + 1);
    else
      l_value:=null;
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


def test_a_substituted_schema_name_keeps_the_level():
    source = '''
create or replace noneditionable package body ut_annotation_cache_manager as
  /*
  Licensed under the Apache License, Version 2.0 (the "License").

      http://www.apache.org/licenses/LICENSE-2.0
  */

  procedure update_cache(a_object ut_annotated_object) is
    l_cache_id  integer;
    l_timestamp timestamp := systimestamp;
    pragma autonomous_transaction;
  begin
    if a_object.annotations is not null and a_object.annotations.count > 0 then

      update /*+ no_parallel */ &&ut3_owner..ut_annotation_cache_info i
         set i.parse_time = l_timestamp
       where (i.object_owner, i.object_name) in ((a_object.object_owner, a_object.object_name))
        returning cache_id into l_cache_id;

      if sql%rowcount = 0 then

        insert /*+ no_parallel */ into &&ut3_owner..ut_annotation_cache_info
               (cache_id, object_owner)
        values (&&ut3_owner..ut_annotation_cache_seq.nextval, a_object.object_owner)
          returning cache_id into l_cache_id;
      end if;
    end if;
    commit;
  end;

end;
/
'''

    assert nesting_by_function(source) == {'update_cache': (2, 2)}


@pytest.mark.parametrize('statements, expected', [
    ('IF ready THEN start_job;\nIf urgent Then notify; End If; END IF;', 2),
    ('if ready then stop;\nif urgent then notify;\nif late then warn; end if; end if; end if;', 3),
    ('if ready then stop; elsif waiting then start_job;\nif urgent then notify; end if; end if;', 2),
    ('if ready then stop; else\nif urgent then notify; end if; end if;', 2),
    ('loop\nif ready then stop; end if; end loop;\nif ready then stop;\nif urgent then notify; end if; end if;', 2),
    ("if ready then stop; -- don't stop if urgent\nif urgent then notify; end if; end if;", 2),
    ('if ready then stop; /* if urgent */\nif urgent then notify; end if; end if;', 2),
    ('if ready then for job in jobs loop while busy loop stop; end loop; end loop; end if;', 3),
    ('if ready then stop; end if;\nif urgent then notify; end if;', 1),
    ('if ready then stop; end if;\nif late then warn; elsif urgent then notify; end if;', 1),
])
def test_an_if_stays_open_until_its_end_if(statements, expected):
    assert nesting_of(statements) == (expected, expected)


@pytest.mark.parametrize('statement', [
    "log(replace(name, 'a'))", 'id := a / b * (c - d) + e ** 2',
    'late := a != b or c ^= d or e <> f or g <= h', 'log(count(*))',
    'late := jobs%found or jobs%notfound or jobs%isopen or jobs%rowcount = 1',
    'id := sql%bulk_rowcount(1) + sql%bulk_exceptions.count', 'ids(id).name := job_type(name => null)',
    'for id in 1 .. 9 loop log(id); end loop', 'select a, b into c, d from jobs where id = 1', 'q := 1',
    'insert into &&owner..jobs values (1)', 'merge into &owner..jobs using ids on (id = 1) when matched then update set id = 2',
])
def test_plain_package_code_keeps_the_level(statement):
    assert nesting_of(OPEN_IF.replace('stop', statement)) == (2, 2)


def test_a_backslash_does_not_open_a_level():
    """PL/SQL has no backslash escape, but the tokenizer reads one."""
    statements = r'''
if ready then path := '\'; end if;
path := 'b';
if urgent then notify; end if;'''

    assert nesting_of(statements) == (1, 1)


SUBSTITUTIONS = [
    ('v := %', 'type;', 'rowtype;'), ('v := n%', 'type;', 'rowtype;'),
    ("v := q'!&", "finish!';", "start!';"), ('v := (1,', 'finish);', 'start);'), ('v := (1+=', 'finish);', 'start);'),
    ('select 1 into &', 'finish..;', 'start..;'), ('null; /* & ', 'finish */', 'start */'), ('null; /* ^ ', 'finish */', 'start */'),
    ('null; /*', 'finish*/', 'start*/'), ('null; /*x* ', 'finish*/', 'start*/'), ('null; --', 'finish\n', 'start\n'),
    ("v := q'[", "finish]';", "start]';"), ("v := q'^", "finish^';", "start^';"), ("v := nq'$", "finish$';", "start$';"),
    ('select 1 into &', 'finish..v from dual;', 'start..v from dual;'), ('v := extract(day from &', 'finish..v);', 'start..v);'),
    ('null%', 'found;', 'notfound;'), ('v := 1%', 'found;', 'notfound;'), ('null(', 'finish);', 'start);'),
    ('null.', 'finish;', 'start;'), ('return.', 'finish;', 'start;'),
    ('null; /*x,', 'finish*/', 'start*/'), ('null; /*x+', 'finish*/', 'start*/'), ("v := 'x,", "finish';", "start';"),
    ("v := '& ", "finish';", "start';"), ('v := job%', 'finish;', 'start;'),
    ('v := /*^', 'finish*/;', 'start*/;'), ('stop; -- ^', 'finish\n', 'start\n'),
    *((before, 'finish;', 'start;') for before in (
        'v := <', 'v := ,', 'v := 1 ,', 'v := *', 'v := 1 )', 'v := .', 'v := 1 .',
        'stop*', 'stop *', 'stop ,', 'stop <', 'stop+', 'stop||', 'log(1) *', 'log(1)-', 'log(1) (1) =',
        'return 1 ,', 'commit*', 'null,', 'update jobs set id = 1 ,', "v := 'a'", "log('^",
        '&', '&&', 'v := &', 'update &', 'update a.&', 'v := &&owner..')),
]


@pytest.mark.parametrize('before, finish, start', SUBSTITUTIONS)
def test_substituted_code_that_can_hide_an_end_if_adds_no_level(before, finish, start):
    """SQL*Plus replaces &finish, or the symbol that SET DEFINE selects: finish can be `1; end if`."""
    closing = "');" if before.endswith("'^") else ''
    finish, start = (text[:-1] + closing if closing else text for text in (finish, start))
    statements = ('if ready then\n' + before + finish + '\nif urgent then notify; end if;\n'
                  + before + start + '\nend if;')

    assert nesting_of(statements) == (1, 1)


@pytest.mark.parametrize('statement', [
    '%finish', '$finish', '*finish', '-finish', '<finish', '=finish', '(finish)', 'v := (finish', 'v := 1 (finish', '<<finish', '/finish',
    '&finish..stop', 'id := &finish',
    *(f'id := job {symbol}finish' for symbol in '^~!?@\\}|[]`:_%$'),
    "text := '&finish'", "text := q'&quote.x'", "text := q'^quote.x'", "text := nq'^quote.x'",
    'stop; -- &finish\nstop', 'stop /* &finish */',
])
def test_a_symbol_that_can_stand_for_other_text_adds_no_level(statement):
    assert nesting_of('if ready then\n' + statement + ';\nif urgent then notify; end if;\nend if;')[1] == 1


@pytest.mark.parametrize('opening', ['^open', '&open', '*open', 'v := n%type', 'v := <open', 'v := 1 ,open', 'log(1)-open'])
def test_substituted_code_before_an_if_adds_no_level(opening):
    """The text can start a comment that hides both IFs."""
    assert nesting_of(opening + ';\n' + OPEN_IF) == (1, 1)


@pytest.mark.parametrize('symbol', ['&', '%', ':', '*', '<<'])
def test_an_if_after_a_substituted_name_on_its_line_adds_no_level(symbol):
    """SQL*Plus can put -- in place of the first name, which hides the rest of the line."""
    statements = '''
if ready then stop; end if;
exception
''' + symbol + '''trace when no_data_found then if late then warn; if urgent then
notify; end if; end if; raise;
when others then raise;'''

    assert nesting_of(statements) == (1, 1)


@pytest.mark.parametrize('before', [
    "define trace = '--'\n",
    'set define *\n',
    "REM don't\nset define *\nREM can't\n",
    '@settings.sql\n',
    'begin null; end;\n/\nset define *\n',
    'create table jobs(id number);\nset define *\n',
    'create or replace view jobs as select 1 id from dual;\nset define *\n',
    "create or replace editionable view jobs as select 1 id from dual;\ndefine trace = '--'\n",
    'create package jobs as end;\n/\nset define *\n',
])
def test_a_package_after_other_sql_plus_commands_gets_no_level(before):
    assert nesting_by_function(before + in_package(OPEN_IF))['run_jobs'] == (1, 1)


@pytest.mark.parametrize('header', [
    'CREATE PACKAGE BODY', '-- the jobs\n\ncreate or replace package body',
    'create or replace editionable package body',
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
    'select 1 as "x\\", 2 as "' + NESTED_IFS + '" into a, b from dual;\nif ready then stop; end if;',
    "path := '\n" + NESTED_IFS + " -- \\'\n;\nif ready then stop; end if;",
    'if ready then id := job.obj#; end if;\nstop;\nif urgent then notify; end if; end_if;',
    'if ready then stop; end if; id := 5//*\n' + NESTED_IFS + ';\n*/1;',
    # An IF or END_IF that is a name, a part of a name or a directive.
    'if ready then stop;\nif$count := 1; end_if$count := 1; end if;',
    'if ready then stop; id := job.if; stop; id := job.end_if; end if;',
    'if ready then stop; id := job.\nif; stop; id := job.end_if; end if;',
    'if ready then stop; $if test $then notify; end if; $else warn; end if; $end',
    'if ready then stop;\n$if test $then\nend if;\n$else\nend if;\n$end\n'
    '$if test $then\nif late then\n$else\nif urgent then\n$end\nstop; end if;',
])
def test_code_in_doubt_adds_no_level(statements):
    assert nesting_of(statements) == (1, 1)


def test_a_bare_carriage_return_ends_a_line_comment():
    assert nesting_of('if ready then stop; -- note\rend if;\nif urgent then notify; end if;') == (1, 1)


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


@pytest.mark.parametrize('statement, expected', [
    ('id := case when ready then 1 end', {'run_one': (1, 0), 'run_all': (1, 1)}),
    ('begin stop; end', {'run_one': (0, 0), '*global*': (1, 1)}),
    ('begin stop; end stop', {'run_one': (0, 0), '*global*': (1, 1)}),
])
def test_code_after_an_inner_end_adds_no_level(statement, expected):
    """The reader ends run_one at the inner END, so the code after it can count for run_all."""
    source = '''
create package body jobs as
  procedure run_all is
    procedure run_one is
    begin
      ''' + statement + ''';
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

    assert nesting_by_function(source) == expected


@pytest.mark.parametrize('tokens', [[], ['END_IF'], ['IF'], ['if', 'if'], ['a', '\n', ';'], ['create', 'package', '']])
def test_a_reader_without_a_context_reads_the_tokens(tokens):
    reader = PLSQLReader(None)

    assert list(reader(tokens, reader)) == tokens


@pytest.mark.parametrize('extensions, expected', [([], (0, 0)), (['nd'], (2, 0)), (['ns'], (0, 2))])
def test_only_the_metrics_of_the_loaded_extensions_change(extensions, expected):
    analyzer = FileAnalyzer(get_extensions(extensions))

    function = analyzer.analyze_source_code('jobs.pkb', in_package(OPEN_IF)).function_list[0]

    assert (function.max_nesting_depth, getattr(function, 'max_nested_structures', 0)) == expected


def nesting_of(statements):
    return nesting_by_function(in_package(statements))['run_jobs']


def in_package(statements):
    return ('create package body jobs as\nprocedure run_jobs is\nbegin\n' + statements
            + '\nend;\nend jobs;\n/\n')


def nesting_by_function(source):
    analyzer = FileAnalyzer(get_extensions(['nd', 'ns']))
    return {function.name: (function.max_nesting_depth, function.max_nested_structures)
            for function in analyzer.analyze_source_code('jobs.pkb', source).function_list}
