from lizard import FileAnalyzer, get_extensions


def createTestContext():
    return FileAnalyzer(get_extensions(['nd']))
