import unittest

from .testLua import get_function_list


class Test_Lua_if_after_a_call(unittest.TestCase):
    """An `if` on the line of a call is read as a Ruby modifier until its
    `then`."""

    def test_function_in_the_condition(self):
        result = get_function_list('''
function a()
  f() if g(function() return 1 end) then x() end
end

function b()
  return 1
end
''')
        self.assertEqual(
            [('a', 2, 4), ('b', 6, 8)],
            [(f.name, f.start_line, f.end_line) for f in result])
