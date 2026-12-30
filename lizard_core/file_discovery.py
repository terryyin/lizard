"""
File discovery: walking the given paths, applying exclusion patterns,
language selection and .gitignore rules, and dropping duplicate files.
"""
import os
import hashlib
from fnmatch import fnmatch
from lizard_languages import get_reader_for
from lizard_ext import auto_open, auto_read
from .gitignore_rules import GitignoreRules


def md5_hash_file(full_path_name):
    ''' return md5 hash of a file '''
    try:
        with auto_open(full_path_name, mode='r') as source_file:
            code_md5 = hashlib.md5(source_file.read().encode('utf-8'))
        return code_md5.hexdigest()
    except IOError:
        return None
    except UnicodeDecodeError:
        return None
    except UnicodeEncodeError:
        return None


def _build_gitignore_spec(patterns):
    '''Builds the matcher from the lines of a .gitignore file.'''
    return GitignoreRules(patterns)


def get_all_source_files(paths, exclude_patterns, lans, use_gitignore=True):
    '''
    Function counts md5 hash for the given file and checks if it isn't a
    duplicate using set of hashes for previous files.

    If use_gitignore is true and a .gitignore file is found in any of the
    given paths, it will be used to filter out files that match the gitignore
    patterns.
    '''
    hash_set = set()
    gitignore_spec = None
    base_path = None

    def _load_gitignore():
        nonlocal gitignore_spec, base_path
        for path in paths:
            gitignore_path = os.path.join(path, '.gitignore')
            if os.path.exists(gitignore_path):
                # Only a line feed ends a line in git.
                gitignore_file = auto_read(
                    gitignore_path, newline='',
                    encoding='utf-8', errors='surrogateescape')
                gitignore_spec = _build_gitignore_spec(
                    gitignore_file.split('\n'))
                base_path = path
                break

    def _support(reader):
        return not lans or set(lans).intersection(
            reader.language_names)

    def _is_ignored(pathname):
        if gitignore_spec is None:
            return False
        try:
            rel_path = os.path.relpath(pathname, base_path)
        except ValueError:  # It is on another Windows drive.
            return False
        # Normalize path separators for consistent matching
        return gitignore_spec.match_file(rel_path.replace(os.sep, '/'))

    def _validate_file(pathname):
        if _is_ignored(pathname):
            return False
        return (
            pathname in paths or (
                get_reader_for(pathname) and
                _support(get_reader_for(pathname)) and
                all(not fnmatch(pathname, p) for p in exclude_patterns) and
                _not_duplicate(pathname)))

    def _not_duplicate(full_path_name):
        fhash = md5_hash_file(full_path_name)
        if not fhash or fhash not in hash_set:
            hash_set.add(fhash)
            return True

    def all_listed_files(paths):
        for path in paths:
            if os.path.isfile(path):
                yield path
            else:
                for root, _, files in os.walk(path, topdown=False):
                    for filename in files:
                        yield os.path.join(root, filename)

    if use_gitignore:
        _load_gitignore()
    return filter(_validate_file, all_listed_files(paths))
