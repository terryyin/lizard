import pytest

from lizard import FileAnalyzer, get_extensions


def test_if_after_a_statement_is_nested_in_the_if_around_it():
    source = '''
create or replace procedure update_cache(a_object ut_annotated_object) is
  l_cache_id integer;
begin
  if a_object.annotations.count > 0 then
    update ut_annotation_cache_info i set i.parse_time = systimestamp
      returning cache_id into l_cache_id;
    if sql%rowcount = 0 then
      insert into ut_annotation_cache_info (object_name) values (a_object.object_name);
    end if;
    delete from ut_annotation_cache c where cache_id = l_cache_id;
  end if;
end;
/
'''

    functions = nesting_by_function(source)

    assert functions == {'update_cache': (2, 2)}


@pytest.mark.parametrize('statements', [
    'if ready then start_job; if urgent then notify; end if; end if;',
    'IF ready THEN start_job; IF urgent THEN notify; END IF; END IF;',
    'If ready Then start_job; If urgent Then notify; End If; End If;',
    'if ready then null; elsif late then start_job; if urgent then notify; end if; end if;',
    'if ready then null; else start_job; if urgent then notify; end if; end if;',
    'if ready then if urgent then notify; end if; start_job; if late then warn; end if; end if;',
    'for job in 1 .. 9 loop start_job; if urgent then notify; end if; end loop;',
    'for job in (select id from jobs) loop start_job; if urgent then notify; end if; end loop;',
    'while ready loop start_job; if urgent then notify; end if; end loop;',
    'loop start_job; exit when done; if urgent then notify; end if; end loop;',
    '<<jobs>> loop start_job; if urgent then notify; end if; end loop jobs;',
    'if ready then start_job; loop notify; exit when done; end loop; end if;',
    'if ready then start_job; for job in 1 .. 9 loop notify; end loop; end if;',
    'if ready then start_job; while urgent loop notify; end loop; end if;',
    'if ready then start_job; else if urgent then notify; end if; end if;',
])
def test_blocks_stay_open_after_a_statement(statements):
    assert nesting_of(statements) == (2, 2)


def test_every_enclosing_block_counts():
    statements = '''
for job in 1 .. 9 loop
  start_job;
  while ready loop
    start_job;
    if urgent then
      start_job;
      loop notify; exit when done; end loop;
    end if;
  end loop;
end loop;
'''

    assert nesting_of(statements) == (4, 4)


@pytest.mark.parametrize('statements', [
    'if ready then start_job; end if; if urgent then notify; end if;',
    'if ready then start_job; elsif urgent then notify; elsif late then warn; else stop; end if;',
    'loop start_job; exit when done; end loop; if urgent then notify; end if;',
    'for job in 1 .. 9 loop start_job; end loop; while urgent loop notify; end loop;',
    'loop start_job; continue when ready; exit; end loop;',
    'if ready then null; end if; forall job in 1 .. 9 insert into jobs values (job); '
    'if urgent then notify; end if;',
])
def test_blocks_after_a_closed_block_are_siblings(statements):
    assert nesting_of(statements) == (1, 1)


@pytest.mark.parametrize('statements, expected', [
    ('case state when 1 then start_job; if urgent then notify; end if; end case;', (2, 1)),
    ('CASE state WHEN 1 THEN start_job; IF urgent THEN notify; END IF; END CASE;', (2, 1)),
    ('case when ready then start_job; else notify; end case; if urgent then notify; end if;', (1, 1)),
    ('if ready then start_job; state := case when urgent then 1 else 2 end; end if;', (2, 1)),
    ('if case when ready then 1 else 2 end = 1 then start_job; end if;', (2, 1)),
    ('while case when ready then 1 else 2 end = 1 loop start_job; end loop;', (2, 1)),
    ('for job in (select case when ready then 1 else 2 end as state from jobs) loop '
     'start_job; end loop;', (2, 1)),
    ('state := case when ready then case when urgent then 1 else 2 end else 3 end;', (2, 0)),
])
def test_case_is_a_level_but_not_a_structure(statements, expected):
    assert nesting_of(statements) == expected


@pytest.mark.parametrize('statements, expected', [
    ('open jobs for select id from queue; if ready then start_job; end if;', (1, 1)),
    ('if ready then start_job; open jobs for select id from queue; end if;', (1, 1)),
    ('if ready then select id into job from queue for update; end if;', (1, 1)),
    ('for job in (select id from queue for update) loop start_job; end loop;', (1, 1)),
    ('open jobs for select id from queue; loop start_job; exit when done; end loop;', (1, 1)),
    ('open jobs for select case when ready then 1 else 2 end from queue;', (1, 0)),
])
def test_for_without_a_loop_is_not_a_level(statements, expected):
    assert nesting_of(statements) == expected


@pytest.mark.parametrize('statements', [
    'begin start_job; if urgent then notify; end if; end;',
    'begin start_job; exception when others then warn; if urgent then notify; end if; end;',
    'declare job number; begin start_job; if urgent then notify; end if; end;',
])
def test_a_plain_block_is_not_a_level(statements):
    assert nesting_of(statements) == (1, 1)


def test_conditional_compilation_is_not_a_level():
    assert nesting_of('$if dbms_db_version.version > 12 $then start_job; '
                      'if urgent then notify; end if; $else notify; $end') == (1, 1)


def test_an_exception_handler_is_not_a_level():
    assert nesting_of('start_job; exception when others then warn; '
                      'if urgent then notify; if late then warn; end if; end if;') == (2, 2)


def test_block_inside_a_structure_keeps_its_level():
    assert nesting_of('if ready then start_job; begin notify; '
                      'if urgent then warn; end if; end; end if;') == (2, 2)


def test_each_function_of_a_package_has_its_own_blocks():
    source = '''
create or replace package body jobs as
  procedure start_all(ready boolean) is
    state number := case when enabled then 1 else 2 end;
    procedure notify_all is
    begin
      loop notify; if urgent then warn; if late then stop; end if; end if; exit; end loop;
    end;
  begin
    if ready then start_job; notify_all; end if;
  end;

  function is_done(job number) return boolean is
  begin
    if job > 1 then check_job(job); while busy loop wait; end loop; end if;
    return true;
  end is_done;

  procedure stop_all is
  begin
    stop;
  end;
end jobs;
/
create or replace trigger jobs_audit before update on queue for each row
begin
  if :new.state = 1 then audit_job; if :old.state = 2 then warn; end if; end if;
end;
/
'''

    functions = nesting_by_function(source)

    assert functions == {
        'notify_all': (3, 3), 'start_all': (1, 1), 'is_done': (2, 2),
        'stop_all': (0, 0), 'jobs_audit': (2, 2)}


@pytest.mark.parametrize('extension, expected', [('nd', (2, 0)), ('ns', (0, 1))])
def test_each_metric_works_alone(extension, expected):
    source = in_procedure('if ready then start_job; state := case when urgent then 1 end; end if;')
    analyzer = FileAnalyzer(get_extensions([extension]))

    function = analyzer.analyze_source_code('jobs.pkb', source).function_list[0]

    assert (getattr(function, 'max_nesting_depth', 0),
            getattr(function, 'max_nested_structures', 0)) == expected


def nesting_of(statements):
    return nesting_by_function(in_procedure(statements))['run_jobs']


def in_procedure(statements):
    return 'create procedure run_jobs is\nbegin\n' + statements + '\nend;\n/\n'


def nesting_by_function(source):
    analyzer = FileAnalyzer(get_extensions(['nd', 'ns']))
    return {function.name: (function.max_nesting_depth, function.max_nested_structures)
            for function in analyzer.analyze_source_code('jobs.pkb', source).function_list
            if function.name != '*global*'}
