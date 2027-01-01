import unittest
import platform
from pathlib import Path
from tempfile import TemporaryDirectory
from unittest.mock import patch
from lizard import get_all_source_files
import os


def which_system():
    return platform.system()


def _wire_gitignore_fs_mocks(mock_exists, mock_relpath):
    '''Makes os.path.exists/relpath behave as if only a .gitignore exists
    on disk, so gitignore-matching tests don't need real filesystem access.
    '''
    def exists_side_effect(path):
        return path.endswith('.gitignore')
    mock_exists.side_effect = exists_side_effect

    def relpath_side_effect(path, start):
        if path.startswith('./'):
            path = path[2:]
        return path.replace(os.sep, '/')
    mock_relpath.side_effect = relpath_side_effect


class TestFilesFilter(unittest.TestCase):
    def test_gitignore_selects_the_files_that_git_keeps(self):
        cases = [
            ('*\n!*.go\n!*/', {
                'main.go': True,
                'data/a.go': True,
                'data/tool.py': False,
            }),
            ('build/\n!build/keep.py', {
                'build/keep.py': False,
                'src/build/drop.py': False,
                'src/build.py': True,
            }),
            ('/out/*\n!/out/keep/', {
                'out/drop.py': False,
                'out/keep/a.py': True,
                'src/out/a.py': True,
            }),
            ('logs/**\n!logs/keep.py', {
                'logs/keep.py': True,
                'logs/day/drop.py': False,
                'logs.py': True,
            }),
            ('/**/generated/', {
                'generated/a.py': False,
                'src/generated/b.py': False,
                'src/keep.py': True,
            }),
            ('src/**/gen.py', {
                'src/gen.py': False,
                'src/a/b/gen.py': False,
                'lib/gen.py': True,
            }),
            # Many wildcards must not take exponential time.
            ('**/' * 16 + 'gen.py', {
                'a/' * 16 + 'gen.py': False,
                'a/' * 16 + 'keep.py': True,
            }),
            ('**\\/' * 14 + 'gen.py', {
                'a/' * 40 + 'gen.py': False,
                'a/' * 40 + 'keep.py': True,
            }),
            ('*?' * 10 + 'b.py', {
                '\u6f22' * 12 + 'b.py': False,
                '\u6f22' * 12 + '.py': True,
            }),
            ('*a' * 10 + '[', {
                'a' * 40 + '.py': True,
            }),
            ('[[:\\][:digit:]].py', {
                '1.py': False,
                '].py': False,
                'a.py': True,
            }),
            # The first match of a part is not always the right one.
            ('**/a*b/**/c*d*.py', {
                'a/ab/c/cxd.py': False,
                'a/ab/c/dc.py': True,
            }),
            # Git differs from its documentation after a plain start.
            ('build**/generated.py', {
                'build-debug/generated.py': False,
                'build-debug/lib/generated.py': False,
                'generated.py': True,
            }),
            ('b?ild**/generated.py', {
                'build-debug/generated.py': False,
                'build-debug/lib/generated.py': True,
            }),
            ('*.py\n!build**', {
                'build.py': True,
                'build-debug/drop.py': False,
            }),
            (r'/**/build\/**/generated.py', {
                'build/generated.py': False,
                'build/lib/generated.py': False,
                'other/build/lib/generated.py': False,
            }),
            (r'src/**\/gen.py', {
                'src/gen.py': True,
                'src/a/b/gen.py': False,
            }),
            ('snapshot[[:digit:]].py', {
                'snapshot1.py': False,
                'snapshot2.py': False,
                'snapshotd].py': True,
            }),
            (r'snapshot[\/[:digit:]].py', {
                'snapshot1.py': False,
                'snapshotd].py': True,
            }),
            ('[!a-c-]*.py', {
                'a.py': True,
                'b.py': True,
                '-.py': True,
                'd.py': False,
            }),
            (r'[]\-z-a0].py', {
                '].py': False,
                '-.py': False,
                '0.py': False,
                'z.py': False,
                'b.py': True,
            }),
            ('a[!b]c.py', {
                'a/c.py': True,
                'a-c.py': False,
            }),
            ('[draft*.py\n*.tmp.py', {
                '[draft]report.py': True,
                'report.tmp.py': False,
            }),
            ('*.py\n![draft*.py\n![[:digits:]]*.py', {
                '[draft]report.py': False,
                '1.py': False,
            }),
            (r'\[draft*.py', {
                '[draft]report.py': False,
                'report.py': True,
            }),
            ('\\#a.py\n\\!b.py\n#c.py', {
                '#a.py': False,
                '!b.py': False,
                '#c.py': True,
            }),
            ('a.py  \n b.py\nc.py\t', {
                'a.py': False,
                'b.py': True,
                ' b.py': False,
                'c.py': True,
            }),
            ('b.py\r\na.py\r', {
                'a.py': False,
                'b.py': False,
                'c.py': True,
            }),
            # A line ends with a line feed. GitHub's macOS template has this set.
            ('*.tmp.py\r\nIcon[\r]\n', {
                'a.tmp.py': False,
                ']/a.py': True,
            }),
            # Git compares bytes, and this letter has two of them.
            ('caf?.py\nna??f.py', {
                'caf\u00e9.py': True,
                'na\u00eff.py': False,
            }),
            ('caf\u00e9/\n', {
                'caf\u00e9/a.py': False,
                'cafe/a.py': True,
            }),
            # The first rule has a byte that is not UTF-8.
            ('*\udce9\n*.tmp.py\n', {
                'a.py': True,
                'a.tmp.py': False,
            }),
        ]
        for gitignore, files in cases:
            with self.subTest(gitignore=gitignore):
                kept = self._kept_files(gitignore, files)
                self.assertEqual({path for path in files if files[path]}, kept)

    @unittest.skipIf(which_system() == "Windows", "no names with a last space")
    def test_gitignore_keeps_an_escaped_space_at_the_end_of_a_line(self):
        kept = self._kept_files('draft\\  \n', ['draft /a.py', 'draft/a.py'])
        self.assertEqual({'draft/a.py'}, kept)

    def test_gitignore_skips_only_the_line_that_ends_with_a_backslash(self):
        kept = self._kept_files('node_modules/\nbin\\Debug\\\n*.tmp.py\n', [
            'node_modules/a.py', 'bin/Debug/a.py', 'a.tmp.py', 'a.py'])
        self.assertEqual({'bin/Debug/a.py', 'a.py'}, kept)

    def test_first_gitignore_applies_to_all_given_paths(self):
        kept = self._kept_files('*\n!*.py\n*.generated.py\nbuild/\n', [
            'app.py', 'src/drop.py',
            '../other/app.py', '../other/src/a.py',
            '../other/app.generated.py', '../other/build/a.py',
        ], roots=['.', '../other'], other_gitignore='app.py\n')
        self.assertEqual(
            {'app.py', '../other/app.py', '../other/src/a.py'}, kept)

    def test_gitignore_accepts_a_windows_name_that_is_not_text(self):
        kept = self._kept_names(
            '*.tmp.py\n', ['a\ud800.py', 'a\ud800.tmp.py'],
            lambda name: name.encode('utf-8', 'surrogatepass'))
        self.assertEqual(['a\ud800.py'], kept)

    def test_gitignore_compares_the_bytes_of_a_name_in_a_latin_1_locale(self):
        cafe = 'caf\u00e9.py'.encode('utf-8').decode('latin-1')
        kept = self._kept_names(
            'caf\u00e9.py\n', [cafe, 'cafe.py'],
            lambda name: name.encode('latin-1'))
        self.assertEqual(['cafe.py'], kept)

    @patch.object(os.path, "relpath", side_effect=ValueError("path is on mount 'D:', start on mount 'C:'"))
    @patch.object(os.path, "exists", side_effect=lambda path: path.startswith('C:/src'))
    @patch.object(os.path, "isfile", return_value=True)
    @patch("lizard_core.file_discovery.auto_read", return_value="# Nothing yet\n")
    def test_gitignore_does_not_apply_to_another_windows_drive(self, *_):
        files = get_all_source_files(["C:/src", "D:/file.py"], [], [])
        self.assertIn("D:/file.py", list(files))

    @staticmethod
    def _kept_names(gitignore, names, fsencode):
        '''For names that the file system of this machine may not have.'''
        with TemporaryDirectory() as directory:
            (Path(directory) / '.gitignore').write_bytes(gitignore.encode('utf-8'))
            with patch.object(os, "walk", return_value=[(directory, [], names)]), \
                    patch.object(os, "fsencode", side_effect=fsencode), \
                    patch('lizard_core.file_discovery.md5_hash_file', return_value=None):
                kept = list(get_all_source_files([directory], [], []))
            return [os.path.relpath(path, directory) for path in kept]

    @staticmethod
    def _kept_files(gitignore, files, roots=('.',), other_gitignore=None):
        with TemporaryDirectory() as directory:
            root = Path(directory) / 'project'
            for index, path in enumerate(files):
                source_file = root / path
                source_file.parent.mkdir(parents=True, exist_ok=True)
                source_file.write_text('value = %d\n' % index, encoding='utf-8')
            (root / '.gitignore').write_bytes(
                gitignore.encode('utf-8', 'surrogateescape'))
            if other_gitignore:
                (root / roots[-1] / '.gitignore').write_text(
                    other_gitignore, encoding='utf-8')
            kept = list(get_all_source_files(
                [os.path.normpath(root / path) for path in roots], [], []))
            return {os.path.relpath(path, root).replace(os.sep, '/')
                    for path in kept}

    @patch.object(os, "walk")
    def test_no_matching(self, mock_os_walk):
        mock_os_walk.return_value = []
        files = get_all_source_files(["dir"], [], [])
        self.assertEqual(0, len(list(files)))

    @patch.object(os.path, "isfile")
    def test_explicit_file_names(self, mock_isfile):
        mock_isfile.return_value = True
        files = get_all_source_files(["dir/file.c"], [], [])
        self.assertEqual(["dir/file.c"], list(files))

    @patch.object(os.path, "isfile")
    def test_specific_filenames_should_not_be_excluded(self, mock_isfile):
        mock_isfile.return_value = True
        files = get_all_source_files(["dir/file.log"], [], [])
        self.assertEqual(["dir/file.log"], list(files))

    @patch('lizard_core.file_discovery.md5_hash_file')
    @patch.object(os, "walk")
    def test_exclude_file_name(self, mock_os_walk, md5):
        mock_os_walk.return_value = (['.',
                                      None,
                                      ['temp.c', 'useful.cpp']],)
        files = get_all_source_files(["dir"], ["*.c"], [])
        if which_system() == "Windows":
            file_names = [".\\useful.cpp"]
        else:
            file_names = ["./useful.cpp"]
        self.assertEqual(file_names, list(files))

    @patch('lizard_core.file_discovery.md5_hash_file')
    @patch.object(os, "walk")
    def test_assigned_languages(self, mock_os_walk, md5):
        mock_os_walk.return_value = (['.',
                                      None,
                                      ['temp.c', 'useful.cpp', 'x.java', 'x.js']],)
        md5.side_effect = [1, 2, 3, 4, 5, 6, 7, 8, 9, 0]
        files = list(get_all_source_files(["dir"], [], ['cpp', 'java']))
        if which_system() == "Windows":
            file_names = [".\\temp.c", ".\\useful.cpp", ".\\x.java", ".\\x.js"]
        else:
            file_names = ["./temp.c", "./useful.cpp", "./x.java", "./x.js"]
        self.assertIn(file_names[0], files)
        self.assertIn(file_names[1], files)
        self.assertIn(file_names[2], files)
        self.assertNotIn(file_names[3], files)

    @patch.object(os, "walk")
    def test_exclude_folder(self, mock_os_walk):
        mock_os_walk.return_value = (['ut',
                                      None,
                                      ['useful.cpp']],)
        files = get_all_source_files(["dir"], ["ut/*"], [])
        self.assertEqual([], list(files))

    @patch.object(os, "walk")
    def test_exclude_folder_recursively(self, mock_os_walk):
        mock_os_walk.return_value = (['ut/something',
                                      None,
                                      ['useful.cpp']],)
        files = get_all_source_files(["dir"], ["ut/*"], [])
        self.assertEqual([], list(files))

    @patch.object(os, "walk")
    def test_exclude_none_supported_files(self, mock_os_walk):
        mock_os_walk.return_value = (['.',
                                      None,
                                      ['useful.txt']],)
        files = get_all_source_files(["dir"], ['exclude_me'], [])
        self.assertEqual([], list(files))

    @patch.object(os, "walk")
    @patch("lizard_core.file_discovery.auto_open", create=True)
    def test_duplicates(self, mock_open, mock_os_walk):
        mock_os_walk.return_value = (['.',
                                      None,
                                      ['f1.cpp', 'f2.cpp']],)
        file_handle = mock_open.return_value.__enter__.return_value
        file_handle.read.return_value = "int foo(){haha();\n}"
        files = get_all_source_files(["dir"], [], [])
        if which_system() == "Windows":
            file_names = [".\\f1.cpp"]
        else:
            file_names = ["./f1.cpp"]
        self.assertEqual(file_names, list(files))

    @patch.object(os, "walk")
    @patch("lizard_core.file_discovery.auto_open", create=True)
    def test_nonduplicates(self, mock_open, mock_os_walk):
        mock_os_walk.return_value = (['.',
                                      None,
                                      ['f1.cpp', 'f2.cpp']],)
        file_handle = mock_open.return_value.__enter__.return_value
        outs = ["int foo(){{haha({param});\n}}".format(param=i) for i in range(2)]
        file_handle.read.side_effect = lambda: outs.pop()
        files = get_all_source_files(["dir"], [], [])
        if which_system() == "Windows":
            file_names = [".\\f1.cpp", ".\\f2.cpp"]
        else:
            file_names = ["./f1.cpp", "./f2.cpp"]
        self.assertEqual(file_names, list(files))

    @patch.object(os, "walk")
    @patch("lizard_core.file_discovery.auto_open", create=True)
    def test_fail_to_open_file_should_be_allowed(self, mock_open, mock_os_walk):
        mock_os_walk.return_value = (['.',
                                      None,
                                      ['f1.cpp', 'f2.cpp']],)
        file_handle = mock_open.side_effect = IOError
        files = get_all_source_files(["dir"], [], [])
        if which_system() == "Windows":
            file_names = [".\\f1.cpp", ".\\f2.cpp"]
        else:
            file_names = ["./f1.cpp", "./f2.cpp"]
        self.assertEqual(file_names, list(files))

    @patch.object(os.path, "exists")
    @patch.object(os.path, "relpath")
    @patch.object(os, "walk")
    @patch("lizard_core.file_discovery.auto_read")
    def test_gitignore_filter(self, mock_auto_read, mock_os_walk, mock_relpath, mock_exists):
        mock_os_walk.return_value = (['.',
                                    None,
                                    ['temp.c', 'node_modules/file.js', 'useful.cpp']], )
        _wire_gitignore_fs_mocks(mock_exists, mock_relpath)
        mock_auto_read.return_value = "node_modules/\n*.c\n"
        
        files = get_all_source_files(["dir"], [], [])
        if which_system() == "Windows":
            file_names = [".\\useful.cpp"]
        else:
            file_names = ["./useful.cpp"]
        self.assertEqual(file_names, list(files))

    @patch.object(os.path, "exists")
    @patch.object(os.path, "relpath")
    @patch.object(os, "walk")
    @patch("lizard_core.file_discovery.auto_read")
    @patch('lizard_core.file_discovery.md5_hash_file')
    def test_gitignore_filter_can_be_disabled(self, md5, mock_auto_read,
                                              mock_os_walk, mock_relpath,
                                              mock_exists):
        mock_os_walk.return_value = (['.',
                                    None,
                                    ['temp.c', 'node_modules/file.js', 'useful.cpp']], )
        md5.side_effect = [1, 2, 3]
        mock_exists.return_value = True
        mock_relpath.side_effect = AssertionError(
            "gitignore matching should not run")
        mock_auto_read.side_effect = AssertionError(
            ".gitignore should not be read")

        files = get_all_source_files(["dir"], [], [], use_gitignore=False)
        if which_system() == "Windows":
            file_names = [".\\temp.c", ".\\node_modules/file.js", ".\\useful.cpp"]
        else:
            file_names = ["./temp.c", "./node_modules/file.js", "./useful.cpp"]
        self.assertEqual(file_names, list(files))

    @patch.object(os.path, "exists")
    @patch.object(os.path, "relpath")
    @patch.object(os, "walk")
    @patch("lizard_core.file_discovery.auto_read")
    def test_tolerates_invalid_windows_gitignore_pattern(self, mock_auto_read,
                                                         mock_os_walk,
                                                         mock_relpath,
                                                         mock_exists):
        mock_os_walk.return_value = (['.',
                                    None,
                                    ['useful.cpp']], )
        _wire_gitignore_fs_mocks(mock_exists, mock_relpath)
        mock_auto_read.return_value = "bin\\Debug\\\n"

        files = get_all_source_files(["dir"], [], [])
        if which_system() == "Windows":
            file_names = [".\\useful.cpp"]
        else:
            file_names = ["./useful.cpp"]
        self.assertEqual(file_names, list(files))

    @patch.object(os.path, "exists")
    @patch.object(os.path, "relpath")
    @patch.object(os, "walk")
    @patch("lizard_core.file_discovery.auto_read")
    def test_valid_gitignore_patterns_still_apply_with_invalid_lines(self,
                                                                     mock_auto_read,
                                                                     mock_os_walk,
                                                                     mock_relpath,
                                                                     mock_exists):
        mock_os_walk.return_value = (['.',
                                    None,
                                    ['temp.c', 'node_modules/file.js', 'useful.cpp']], )
        _wire_gitignore_fs_mocks(mock_exists, mock_relpath)
        mock_auto_read.return_value = "node_modules/\nbin\\Debug\\\n"

        files = get_all_source_files(["dir"], [], [])
        if which_system() == "Windows":
            file_names = [".\\temp.c", ".\\useful.cpp"]
        else:
            file_names = ["./temp.c", "./useful.cpp"]
        self.assertEqual(file_names, list(files))
