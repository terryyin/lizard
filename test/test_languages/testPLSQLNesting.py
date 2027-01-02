import re

import pytest

from lizard import FileAnalyzer, get_extensions
from lizard_languages.plsql import PLSQLReader

NESTED = 'if ready then stop; if urgent then notify; end if; end if;'
FLAT = 'if ready then stop; end if; if urgent then notify; end if;'


def in_package(statements):
    return ('create package body jobs as\nprocedure run_jobs is\nbegin\n' + statements
            + '\nend;\nend jobs;\n/\n')


def test_if_after_a_statement_is_nested_in_the_if_around_it():
    source = '''
create or replace package body xml_util as

  function get_tag_value(p_text in varchar2, p_tag in varchar2) return varchar2 as
  begin
    l_begin:=instr(p_text, '<' || p_tag || '>');

    if l_begin > 0 then
      l_end:=instr(p_text, '</' || p_tag || '>');

      -- if tag not found, get rest of string
      if l_end = 0 then
        l_end:=length(p_text);
      else
        l_end:=l_end - 1;
      end if;

      l_value:=substr(p_text, l_begin, l_end - l_begin + 1);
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
    (NESTED.upper(), 2),
    ('if ready then stop; if urgent then notify; if late then warn; end if; end if; end if;', 3),
    ('if ready then stop; elsif waiting then stop; else stop; if urgent then notify; end if; end if;', 2),
    ('if ready then log(a,b); if urgent then log(a||b); end if; end if;', 2),
    ("if ready then log(q'[don't]'); if urgent then notify; end if; end if;", 2),
    ("if ready then log(q'[don't\nstop]'); if urgent then notify; end if; end if;", 2),
    ("if ready then end_if := 1; log('def'); if urgent then notify; end if; end if;", 2),
    ('if ready then id := id /\n2; id := id\n/ 2; if urgent then notify; end if; end if;', 2),
    ('if ready then select id into id from jobs@remote; if urgent then notify; end if; end if;', 2),
    ("if ready then log('a\n/ b\n.c'); if urgent then notify; end if; end if;", 2),
    ('if ready then select id into id from jobs; if urgent then notify; end if; end if;', 2),
    ('if ready then stop; <<check_urgent>> if urgent then notify; end if; end if;', 2),
    ('if ready then stop; for job in (select max(id) from jobs) loop if urgent then stop; '
     'if late then warn; end if; end if; end loop; end if;', 3),
    (FLAT, 1),
    ('if ready then log(a,b); end if; if urgent then notify; elsif late then warn; end if;', 1),
])
def test_an_if_stays_open_until_its_end_if(statements, expected):
    assert nesting_of(statements) == (expected, expected)


@pytest.mark.parametrize('first, second, expected', [
    (NESTED, FLAT, {'run_one': (2, 2), 'run_jobs': (1, 1)}),
    (FLAT, NESTED, {'run_one': (1, 1), 'run_jobs': (2, 2)}),
])
def test_each_function_has_its_own_open_ifs(first, second, expected):
    source = in_package(second).replace('begin', 'procedure run_one is begin ' + first + ' end;\nbegin')

    assert nesting_by_function(source) == expected


def test_a_package_after_another_package_has_nested_ifs():
    source = 'create package jobs as\nprocedure run_jobs;\nend;\n/\n' + in_package(NESTED)

    assert nesting_by_function(source)['run_jobs'] == (2, 2)


def test_a_procedure_inside_an_if_starts_without_open_ifs():
    """Master counts two structures here."""
    statements = ('if ready then declare procedure run_one is begin if urgent then notify; end if; end; '
                  'begin run_one; end; end if;')

    assert nesting_by_function(in_package(statements)) == {'run_one': (1, 2)}


@pytest.mark.parametrize('statements', [
    r"if ready then path := '\'; end if; path := 'b'; if urgent then notify; end if;",
    'if ready then id := job.obj#; end if;\nstop; if urgent then notify; end if;',
    'if ready then id := 5//**/2; end if;\nstop; if urgent then notify; end if;',
    'if ready then stop; -- note\rend if;\nif urgent then notify; end if;',
    "text := q'\fa'; if ready then stop; 'b\f'; if urgent then notify; end if;",
])
def test_code_that_the_tokenizer_misreads_adds_no_level(statements):
    assert nesting_of(statements) == (1, 1)


@pytest.mark.parametrize('statements, expected', [
    ('if ready then stop; $if test $then if late then $else if urgent then $end notify; end if; end if;', (2, 4)),
    ('if ready then stop; elsif if$urgent then notify; end if;', (1, 1)),
    ('if$urgent := 1; if ready then stop; end if;', (1, 1)),
])
def test_a_dollar_sign_can_make_an_if_something_else(statements, expected):
    assert nesting_of(statements) == expected


@pytest.mark.parametrize('statement', [
    'stop &finish', '&finish..stop', 'id := &finish', 'id := &&owner..finish',
    "text := '&finish'", "text := q'!& finish!'",
    'stop; -- &finish\nstop', 'stop /* & finish */', 'select 1 into &finish..id from dual',
    'update &finish', 'update &finish..jobs', 'insert into &finish..jobs values (1)',
])
def test_a_substitution_that_can_hide_an_end_if_adds_no_level(statement):
    """SQL*Plus replaces &finish with any text, such as `1; end if`."""
    assert nesting_of(NESTED.replace('stop', statement)) == (1, 1)


@pytest.mark.parametrize('statement, finish', [
    ('update &finish..jobs;', 'jobs set id = 1; end if; pkg'),
    ('update &finish..5;', 'jobs set id = 1; end if; id := 0'),
    ('insert into &finish..jobs;', 'jobs values (1); end if; pkg'),
    ('update &finish/**/foo..jobs;', 'jobs set id = 1; end if; --'),
])
def test_an_end_if_from_a_substitution_closes_the_level(statement, finish):
    raw = 'if ready then ' + statement + '\nif urgent then notify; end if;'
    expanded = re.sub(r'&finish\.?', finish, raw)

    assert (nesting_of(raw), nesting_of(expanded)) == ((1, 1), (1, 1))


@pytest.mark.parametrize('line_end', ['\n', '\r\n', '\r'])
@pytest.mark.parametrize('command', ['@finish.sql', '@@finish.sql', '  @finish', '@"finish.sql"'])
def test_an_end_if_from_an_included_file_closes_the_level(command, line_end):
    raw = 'if ready then stop;' + line_end + command + line_end + 'stop; if urgent then notify; end if;'
    expanded = raw.replace(command, 'end if;')

    assert (nesting_of(raw), nesting_of(expanded)) == ((1, 1), (1, 1))


@pytest.mark.parametrize('setting', [
    'set define *', 'SET DEF *', "define trace = '--'", "REM don't\nset define *\nREM can't",
    "column text new_value finish\nselect 't set id = 1; end if; --' text from dual;", 'accept finish',
    'create package jobs as end;\n/\nset define *',
    'create package jobs as end;\n.\nrun\nset define *',
    'create package jobs wrapped\na000000\n1f\nabcd\n/\nset define *',
])
def test_a_package_after_other_script_commands_gets_no_level(setting):
    source = in_package(NESTED.replace('stop', 'stop *finish'))

    assert nesting_by_function(setting + '\n' + source)['run_jobs'] == (1, 1)


SETTINGS = 'set define ^\ndefine finish = "stop; end if"\n'
HASH_SETTINGS = '#set define ^\n#define finish = "stop; end if"\n'
RESTART = SETTINGS + 'create package body jobs as\n'


@pytest.mark.parametrize('script_input', [
    '/*\n' + HASH_SETTINGS + '*/\n',
    "text varchar2(99) := '\n" + HASH_SETTINGS + "';\n",
    "text varchar2(99) := q'[\n" + HASH_SETTINGS + "]';\n",
    '/*\n' + HASH_SETTINGS.replace('#', '  #') + '*/\n',
    '/*\r' + HASH_SETTINGS.replace('\n', '\r') + '*/\n',
    '/*\n@settings.sql\n*/\n',
    '/*\n  @@settings\n*/\n',
    "text varchar2(99) := '\n@settings.sql\n';\n",
    '.\nclear buffer\n' + RESTART,
    '\r.\r' + RESTART.replace('\n', '\r'),
    'id number\n.\n' + RESTART,
    'id number\n . \n' + RESTART,
    'id number\n/\n' + RESTART,
    '/*\n.\n' + RESTART + '/* */\n',
    '/*\n/\n' + RESTART + '/* */\n',
    "text varchar2(99) := '\n.\n" + RESTART + "text varchar2(99) := '';\n",
    "text varchar2(99) := '\n/\n" + RESTART + "text varchar2(99) := '';\n",
])
def test_script_input_inside_a_package_adds_no_level(script_input):
    """SQL*Plus runs a line that starts with # or @ and ends its input at a lone period or slash."""
    raw = in_package('if ready then ^finish;\nif urgent then notify; end if;').replace(
        'procedure', script_input + 'procedure', 1)
    expanded = raw.replace('^finish', 'stop; end if')

    assert (nesting_by_function(raw)['run_jobs'], nesting_by_function(expanded)['run_jobs']) == ((1, 1), (1, 1))


@pytest.mark.parametrize('statement, expected', [
    ('null; /*x, finish*/', 2),
    ('null; /*x*/ end if; /**/', 1),
])
def test_text_without_a_setting_is_read_as_it_is(statement, expected):
    last = statement.replace('finish', 'start').replace('end if', 'if ready then null')

    assert nesting_of('if ready then\n' + statement + '\nif urgent then notify; end if;\n' + last
                      + '\nend if;') == (expected, expected)


@pytest.mark.parametrize('source', [
    'create procedure run_jobs as begin if @a = 1 merge jobs using ids on (id = 1) when matched then delete; '
    'if @a = 2 merge jobs using ids on (id = 2) when matched then delete; end',
    'create procedure run_jobs @package int as begin select @package body; if @a = 1 merge jobs using ids on (id = 1) '
    'when matched then delete; if @a = 2 merge jobs using ids on (id = 2) when matched then delete; end',
    in_package('stop;') + 'drop table if exists jobs;\n' + in_package('case when ready then stop; end case; ' + FLAT),
    in_package('begin begin ' + FLAT.replace('end if', 'end /* ready */ if', 1) + ' end; end;'),
    in_package('begin begin ' + FLAT.replace('end if', 'end\nif', 1) + ' end; end;'),
    in_package('if ready then case when urgent then notify; end case; end if;'),
    in_package('select 1 into id from dual if; ' + FLAT),
    in_package('select id if into id from jobs; ' + FLAT),
    in_package('select x$loop if into id from jobs; ' + FLAT),
    in_package('select abs(1) loop, x$loop if into id, b from jobs; ' + FLAT),
    in_package('for job in (select id from jobs) loop stop; end loop; select loop, x$loop if into id, b from jobs; '
               + FLAT),
    in_package('select 1 into id from jobs loop where 2 > if; ' + FLAT),
    in_package('select 1 into id from (select 1 from jobs) loop where 2 > if; ' + FLAT),
])
def test_an_if_outside_another_if_adds_no_level(source):
    assert max(structures for _, structures in nesting_by_function(source).values()) == 1


@pytest.mark.parametrize('source', [
    'create package body jobs as begin\n' + FLAT.replace('end if', 'end /* ready */ if', 1) + '\nend;\n/\n',
    'create package if not exists jobs as end;\n/\n'
    'create package body if not exists jobs as id number; begin if ready then stop; end if; end;\n/\n',
    'create package body jobs as id number; begin select case when a = 1 then if when a = 2 then 0 end '
    'into id from jobs; ' + FLAT + ' end;\n/\n',
    'create package body jobs as cursor ids is (select 1, 2 from dual) union select abs(1) loop, x$loop if from dual; '
    'begin ' + FLAT + ' end;\n/\n',
    'create package body jobs as begin if ready then stop;\n.\n'
    'create package body jobs as begin if urgent then notify; end if; end;\n/\n',
    'create package body jobs as begin if ready then stop;\n/\n'
    'create package body jobs as begin if urgent then notify; end if; end;\n/\n',
    in_package(FLAT) + 'REM if ready then stop;\nREM if urgent then stop;\n',
])
def test_code_outside_a_function_has_no_nested_if(source):
    analyzer = FileAnalyzer(get_extensions(['nd', 'ns', 'outside']))

    functions = analyzer.analyze_source_code('jobs.pkb', source).function_list

    assert max(function.max_nested_structures for function in functions) == 1


@pytest.mark.parametrize('tokens', [[], [''], ['END_IF'], ['IF'], ['create', 'package', '']])
def test_a_reader_without_a_context_reads_the_tokens(tokens):
    reader = PLSQLReader(None)

    assert list(reader(tokens, reader)) == tokens


@pytest.mark.parametrize('extensions, expected', [([], (0, 0)), (['nd'], (2, 0)), (['ns'], (0, 2))])
def test_only_the_metrics_of_the_loaded_extensions_change(extensions, expected):
    analyzer = FileAnalyzer(get_extensions(extensions))

    function = analyzer.analyze_source_code('jobs.pkb', in_package(NESTED)).function_list[0]

    assert (function.max_nesting_depth, getattr(function, 'max_nested_structures', 0)) == expected


def nesting_of(statements):
    return nesting_by_function(in_package(statements))['run_jobs']


def nesting_by_function(source):
    analyzer = FileAnalyzer(get_extensions(['nd', 'ns']))
    return {function.name: (function.max_nesting_depth, function.max_nested_structures)
            for function in analyzer.analyze_source_code('jobs.pkb', source).function_list}
