"""
Extension loading: the default token processors plus the extensions named
with -E, loaded by module name from lizard_ext, and their final results.
"""
from lizard_core.file_analyzer import preprocessing, comment_counter, \
    line_counter, token_counter, condition_counter
from lizard_ext.lizardoutside import LizardExtension as OutsideExtension


def get_extensions(extension_names):
    from importlib import import_module as im

    def expand_extensions(existing):
        for name in extension_names:
            ext = (
                    im('lizard_ext.lizard' + name.lower())
                    .LizardExtension()
                    if isinstance(name, str) else name)
            existing.insert(
                len(existing) if not hasattr(ext, "ordering_index") else
                ext.ordering_index,
                ext)
        return existing

    extensions = expand_extensions([
            preprocessing,
            comment_counter,
            line_counter,
            token_counter,
            condition_counter,
        ])
    # The outside extension ends the current function after its last token.
    # A later extension that reads ahead would still hold tokens of it.
    return sorted(extensions, key=lambda ext: isinstance(ext, OutsideExtension))


def print_extension_results(extensions):
    for extension in extensions:
        if hasattr(extension, 'print_result'):
            extension.print_result()
