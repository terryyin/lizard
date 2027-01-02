import unittest
from lizard import analyze_file, FileAnalyzer, get_extensions
from lizard_languages import get_reader_for, ObjCReader, CLikeReader


class Test_objc_lizard(unittest.TestCase):

    def create_objc_lizard(self, source_code):
        return analyze_file.analyze_source_code("a.m", source_code).function_list

    def test_empty(self):
        result = self.create_objc_lizard("")
        self.assertEqual(0, len(result))

    def test_no_function(self):
        result = self.create_objc_lizard("#import <unistd.h>\n")
        self.assertEqual(0, len(result))

    def test_one_c_function(self):
        result = self.create_objc_lizard("int fun(int a, int b) {}")
        self.assertEqual("fun", result[0].name)

    def test_template_identifier_in_method_comparison(self):
        source = """__attribute__((objc_root_class))
@interface Renderer
@end
@implementation Renderer
- (int)render:(int)template {
    if (template < 4) {
        return 4;
    }
    return template;
}
- (int)minimumWidth { return 4; }
@end
"""

        result = self.create_objc_lizard(source)

        self.assertEqual(
            [("render:", 5, 10), ("minimumWidth", 11, 11)],
            [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_one_objc_function(self):
        result = self.create_objc_lizard("-(void) foo {}")
        self.assertEqual("foo", result[0].name)

    def test_one_objc_function_with_param(self):
        result = self.create_objc_lizard("-(void) replaceScene: (CCScene*) scene {}")
        self.assertEqual("replaceScene:", result[0].name)
        self.assertEqual("replaceScene:( CCScene * )", result[0].long_name)

    def test_one_objc_function_with_two_param(self):
        result = self.create_objc_lizard("- (BOOL)scanJSONObject:(id *)outObject error:(NSError **)outError {}")
        self.assertEqual("scanJSONObject: error:", result[0].name)
        self.assertEqual("scanJSONObject:( id * ) error:( NSError ** )", result[0].long_name)

    def test_one_objc_function_with_three_param(self):
        result = self.create_objc_lizard("- (id)initWithRequest:(NSURLRequest *)request delegate:(id <NSURLConnectionDelegate>)delegate startImmediately:(BOOL)startImmediately{}")
        self.assertEqual("initWithRequest: delegate: startImmediately:", result[0].name)
        self.assertEqual("initWithRequest:( NSURLRequest * ) delegate:( id < NSURLConnectionDelegate > ) startImmediately:( BOOL )", result[0].long_name)

    def test_typedef(self):
        code = """
                typedef void(^alertActionHandler)(void);
                @implementation TestLizard
                - (void)method1 { }
                - (void)method2 { }
                @end
            """
        result = self.create_objc_lizard(code)
        self.assertEqual(2, len(result))
        self.assertEqual("method1", result[0].name)

    def test_implementation(self):
        code = """
            @implementation classname(xx)
            + (return_type)classMethod
            {
                if (failure){
                     //wefailed
                 }
            }
            - (return_type)instanceMethod
            {
                // implementation
            }
            @end
            """
        result = self.create_objc_lizard(code)
        self.assertEqual(2, len(result))
        self.assertEqual("classMethod", result[0].name)

    def test_objc_method_with_block_param(self):
        # issue #365: a block-typed parameter "(void (^)(...))" contains
        # nested parens; the param-type scan must balance them instead of
        # exiting on the inner ')', which previously garbled the selector
        # name and the method's line range.
        code = (
            "@implementation TestLizard\n"
            "+ (UIImage *)sgb_imageWithSize:(CGSize)size "
            "drawBlock:(void (^)(CGContextRef context))drawBlock {\n"
            "    if (!drawBlock) return nil;\n"
            "    return nil;\n"
            "}\n"
            "@end\n"
        )
        result = self.create_objc_lizard(code)
        self.assertEqual(1, len(result))
        self.assertEqual("sgb_imageWithSize: drawBlock:", result[0].name)
        # the desync also corrupted the line range, so pin it too
        self.assertEqual(2, result[0].start_line)
        self.assertEqual(5, result[0].end_line)

    def test_objc_method_with_function_pointer_param(self):
        # same nested-paren path as #365: a function-pointer parameter type
        # (int (*)(int)) must not end the param type at its inner ')'.
        code = (
            "@implementation TestLizard\n"
            "- (void)runWithCallback:(int (*)(int))cb {\n"
            "    return;\n"
            "}\n"
            "@end\n"
        )
        result = self.create_objc_lizard(code)
        self.assertEqual(1, len(result))
        self.assertEqual("runWithCallback:", result[0].name)


class TestObjCLanguage(unittest.TestCase):
    """Tests for the GitHub issue #428 fix - .mm file extension mapping"""
    
    def setUp(self):
        self.analyzer = FileAnalyzer(get_extensions([ObjCReader]))

    def test_mm_extension_maps_to_objc_reader(self):
        """Test that .mm files are correctly mapped to ObjCReader, not CLikeReader"""
        self.assertEqual(ObjCReader, get_reader_for("test.mm"))
        self.assertNotEqual(CLikeReader, get_reader_for("test.mm"))

    def test_m_extension_maps_to_objc_reader(self):
        """Test that .m files are correctly mapped to ObjCReader"""
        self.assertEqual(ObjCReader, get_reader_for("test.m"))

    def test_objective_c_function_parsing(self):
        """Test that Objective-C functions are correctly parsed"""
        code = '''
        - (BOOL)application:(UIApplication *)application willFinishLaunchingWithOptions:(NSDictionary *)launchOptions {
            return YES;
        }
        
        - (void)applicationDidBecomeActive:(UIApplication *)application {
            // Do something
        }
        '''
        result = analyze_file.analyze_source_code("test.mm", code)
        self.assertEqual(2, len(result.function_list))
        self.assertEqual("application: willFinishLaunchingWithOptions:", result.function_list[0].name)
        self.assertEqual("applicationDidBecomeActive:", result.function_list[1].name)

    def test_objective_cpp_function_parsing(self):
        """Test that Objective-C++ functions are correctly parsed in .mm files"""
        code = '''
        - (BOOL)application:(UIApplication *)application willFinishLaunchingWithOptions:(NSDictionary *)launchOptions {
            std::string test = "hello";
            return YES;
        }
        '''
        result = analyze_file.analyze_source_code("test.mm", code)
        self.assertEqual(1, len(result.function_list))
        self.assertEqual("application: willFinishLaunchingWithOptions:", result.function_list[0].name)
        self.assertNotEqual("if", result.function_list[0].name)  # Should not show "if" as function name

class Test_objc_interface(unittest.TestCase):
    """@interface / @protocol are declarations: they contain no implementation."""

    def create_objc_lizard(self, source_code):
        return analyze_file.analyze_source_code("a.m", source_code).function_list

    def test_class_extension_with_instance_variables(self):
        result = self.create_objc_lizard(
            "@interface Foo ()\n"
            "{\n"
            "    int a;\n"
            "}\n"
            "@end\n")
        self.assertEqual([], [f.name for f in result])

    def test_category_with_instance_variables(self):
        result = self.create_objc_lizard(
            "@interface Foo (Private)\n"
            "{\n"
            "    int a;\n"
            "}\n"
            "@end\n")
        self.assertEqual([], [f.name for f in result])

    def test_issue_305_only_the_methods_are_counted(self):
        result = self.create_objc_lizard(
            '#import "OCCFile.h"\n'
            "\n"
            "@interface OCCFile ()\n"
            "{\n"
            "    CppFile* mCppFile;\n"
            "}\n"
            "\n"
            "@end\n"
            "\n"
            "@implementation OCCFile\n"
            "\n"
            "- (id)init\n"
            "{\n"
            "    if (self == [super init])\n"
            "    {\n"
            '        printf("hi");\n'
            "    }\n"
            "    return self;\n"
            "}\n"
            "\n"
            "-(void)dealloc\n"
            "{\n"
            "    delete mCppFile;\n"
            "}\n"
            "\n"
            "@end\n")
        self.assertEqual(["init", "dealloc"], [f.name for f in result])

    def test_protocol_declaration_is_not_a_function(self):
        result = self.create_objc_lizard(
            "@protocol Bar\n"
            "- (void)doIt;\n"
            "@end\n"
            "@implementation Foo\n"
            "- (void)doIt { }\n"
            "@end\n")
        self.assertEqual(["doIt"], [f.name for f in result])

    def test_protocol_forward_declaration_does_not_hide_implementation(self):
        result = self.create_objc_lizard(
            "@protocol Foo;\n"
            "@implementation Bar\n"
            "- (void)doIt { }\n"
            "@end\n")
        self.assertEqual(["doIt"], [f.name for f in result])

    def test_protocol_expression_does_not_hide_following_function(self):
        result = self.create_objc_lizard(
            "@protocol(NSObject)\n"
            "void f() { }\n")
        self.assertEqual(["f"], [f.name for f in result])


class TestObjCPreprocessor(unittest.TestCase):

    def test_parenthesis_after_a_tilde_in_a_branch_of_if(self):
        result = analyze_file.analyze_source_code("a.m", """
int f(int mode, int x) {
#if TARGET_OS_IPHONE
    mode &= ~(1 | 2);
#else
    if (x > 0 && mode) { x--; }
#endif
    return mode;
}
#if TARGET_OS_IPHONE
static int a(int m) { return m & ~(4); }
#else
static int b(int m) { return m; }
#endif
""").function_list
        self.assertEqual(['f', 'a', 'b'], [f.name for f in result])
        # 1, the #if, "if" and "&&"
        self.assertEqual(4, result[0].cyclomatic_complexity)
