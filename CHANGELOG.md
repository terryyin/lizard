# Change Log

## 1.26.3

### Changes
Many counts move closer to the source in this release. Some functions may newly cross a threshold, and others may drop below one.

- Lizard no longer depends on `pathspec`. Its own `.gitignore` matcher follows Git's rules, so a file stays ignored when its parent directory is ignored, and allowlists such as `*`, `!*.go`, `!*/` select the same files as Git (PR #853).
- Files that contain valid UTF-8 are read as UTF-8 on every system. On Windows, names such as `größe` are no longer cut short. Other files are still read in the system encoding (PR #910).
- Code after a Go generated-code marker (`// Code generated ... DO NOT EDIT.`) is ignored, like code after `GENERATED CODE` (PR #868).
- `#lizard forgives(length)` forgives only the listed metrics in Python, Ruby, R, Perl and GDScript, and works above a function in other languages. Lua and PL/SQL accept directives in `--` comments (PR #878).
- A forgive directive between two Python or GDScript functions applies to the function below it (PR #876). In Kotlin, it applies to the declaration that follows an expression body (PR #786).
- C# counts `foreach` loops and each switch expression arm except the discard `_` in CCN (PRs #873, #880).
- C, C++ and Java count array, pointer and reference parameters such as `char *argv[]` (issue #869, PR #870).
- PHP counts `and` and `or` like `&&` and `||` in CCN and cognitive complexity (PR #752).
- `-ENS` counts Rust `match` and `loop` as nested structures (PR #861).

### Bug Fixes
- C and C++: keep the `catch` handlers of a function-try-block in their function (issue #113, PR #909). Preserve bodies after braces in trailing return types and functions near identifiers named `template`. Count `&&` correctly before nested assignments, in split macro arguments, in grouped operands and beside GNU label addresses (PRs #708, #721, #723, #785, #807, #813). `-Ecpre` recognizes directives with spaces after `#` (PR #767).
- C#: statements in accessors and top-level code are no longer reported as functions, and nested strings in interpolated strings no longer end a method early (PRs #667, #885).
- JavaScript and TypeScript: count conditions in template interpolations, and separate logical sequences and ternaries at the right statement, line break or class field (PRs #696, #732, #745, #804, #817). Recognize members named `interface`, identifiers named `elseif`, export aliases named like keywords, functions in destructuring default arrays, class field callbacks and awaited object methods (PRs #714, #725, #748, #749, #811, #818). Distinguish division from regular expressions in more places (PRs #709, #747).
- JavaScript and TypeScript: recursion in cognitive complexity follows optional calls, destructured parameters and nested declarations (PRs #743, #774, #840).
- TypeScript: skip ambient class signatures, and keep type aliases, generic arrow constraints, escaped names, abstract constructor types and call type arguments out of function and complexity results (PRs #736, #790, #792, #800, #838, #841, #844, #845, #864). Svelte skips `<script>` text inside markup expressions (PR #698).
- Kotlin: read raw strings and string templates correctly, end expression bodies at the next statement, and report anonymous functions after a comma (PRs #657, #772, #810, #865).
- Scala: read full method signatures, names in backticks, symbolic names and names with `$`, nested block comments, and code inside string interpolation (PRs #750, #823, #825, #826, #829, #830).
- Go: count callback parameters once, and preserve function boundaries around array result types and declarations without a body (PRs #701, #846).
- Rust: preserve function bodies after braced return types and `quote!` interpolation. Read ranges, float literals and `*=`, `/=`, `%=` as one token each, so token counts go down (PRs #697, #703, #858).
- Python and other languages: keep parameter names when default values span several lines, and read names with combining marks as one word (PRs #705, #881).
- PHP: read `#` comments as comments. An unqualified function call in a method is no longer counted as recursion (PRs #746, #879).
- Ruby: count anonymous parameter slots and keep blocks in modifier conditions inside their method (PRs #731, #760).
- Perl: handle `//` and `//=`, qualified names, package scopes, anonymous prototypes, nested subroutines and formats (PRs #763, #835, #836, #848, #851).
- Erlang: report functions with guards, end functions at their own `end` or dot, and count each argument as one parameter (PRs #874, #875, #884).
- R: read pipes and `%op%` operators as one token, and keep the previous statement out of function names (PRs #871, #901). R and PL/SQL no longer count spaces in NLOC and token count (PR #877).
- Dart: a nullable generic type is no longer counted as a ternary (PRs #759, #891). GDScript reports one-line functions (PR #872). Lua reports colon methods with their full name and parameters (PR #722).
- Nesting depth (ND) and nested structures (`-ENS`) follow `else if` chains, sibling statements, conditions that contain braces, and loop endings more accurately in C-family languages, Go, JavaScript, Kotlin, Lua, PHP, Python, Ruby, Rust, Scala and Swift (PRs #669, #726, #754, #756, #773, #781, #794, #801, #805, #809, #812, #814, #820, #822, #831).
- Cognitive complexity ends logical sequences at statement breaks in Kotlin, Swift and Scala, and keeps them together across `?` in Scala and Rust (PRs #712, #733).
- `-Eexitcount` counts returns separately in nested functions, and general fan-out from `-Eio` no longer depends on the other files in the run (PRs #702, #704).

## 1.26.2

### New Features
- Analyze Groovy sources, Gradle scripts and Jenkinsfiles (PR #592), Twig templates (PR #596), and Svelte components (PRs #575, #589, #599). Svelte reports script functions, markup callbacks and snippets separately from the top-level `(component)`.
- Use `--warnings-to-stderr` to send text warnings to stderr while keeping the report on stdout or in the output file (issue #383, PR #612).

### Changes
- Nesting depth (ND, `-END`) no longer counts `&&` and `||` inside or outside a condition. The ternary `?` still counts. Review `-N`/`--ND` thresholds because some functions may now fall below them. This rule affects ND alone (issue #693).

### Bug Fixes
- Consecutive unbraced `if` statements now stay at the same nesting depth, and an `else if` chain counts as one level for nested structures (`-ENS`) in C++ and JavaScript (issues #573, #574).
- Cognitive complexity counts ternaries in control headers and separates sibling ternaries in argument lists. Both arms of a conditional expression have the same nesting level in brace languages (PRs #586, #684, #795).
- Cognitive complexity no longer counts sibling `if` statements as nested in Java and C# lambda arguments or sibling ternaries as nested in parenthesized JSX.
  In JavaScript, TypeScript and C#, it now counts nested ternaries correctly when an earlier arm contains an object literal or initializer.
- Reports include extension metrics in HTML, preserve double quotes in CSV names and emit function averages once in XML. Serialized declarations retain zero cognitive complexity (issues #495, #570, PRs #689–#692).
- JavaScript and TypeScript handle more semicolon-free statements, keyword-named members, regular expressions, class fields, arrow functions and overload signatures. Vue analyzes script blocks without counting surrounding markup.
- Python recognizes inline function bodies, multiline annotations, continued lines and expressions in f-string format fields. Identifiers named `match` or `case` no longer create spurious decisions.
- C and C++ preserve functions after global shifts and handle commas in the true arm of a ternary. C++ distinguishes rvalue references from logical AND in more declarations and lambda return types.
- Java, Kotlin, Scala and C# preserve more method boundaries around annotations, initializers, bodyless declarations and expression bodies. PHP handles attributes, trait adaptations and reference parameters.
- Rust counts `loop` in CCN and handles block expressions in `match` subjects and commas inside parameter types. Ruby counts `unless` and handles nested percent literals. Lua recognizes long string and comment delimiters and counts control-flow keywords.
- Fortran counts mixed-case keywords and spaced `else if`, distinguishes fixed-form comments from free-form code, and preserves procedure boundaries (issue #863).
- Additional fixes cover string and comment handling, function detection and decision counts in Dart, Erlang, GDScript, Go, Perl, PL/SQL, R, Solidity, Structured Text, Swift, TTCN-3 and Zig.

## 1.26.1

### Bug Fixes
- C/C++, Java, C#, JavaScript, and TypeScript: count the `?` of a ternary between comparisons (`a < b ? c > d : e`); it was read as part of a type argument list, so the CCN was one too low (PR #572)
- Python: count the lines of prefixed triple-quoted strings (`return f"""..."""`) and of f-string literal chunks in NLOC instead of reading them as comments, which could make NLOC negative; a variable named `f`, `r` or `b` before a standalone docstring no longer makes it look prefixed (PR #568)
- JSX and TSX: `//` in element text (`<p>Visit https://example.com</p>`) no longer swallows the closing tag and the functions after it (PR #567)
- JSX and TSX: no empty text token between two adjacent child elements, which crashed `-Eduplicate` with `IndexError` (PR #571)
- Rust: the `||` of a closure without parameters is one token again (PR #569)
- API: `FunctionInfo.cognitive_complexity` is present as `0` for functions without cognitive complexity, matching the CLI (issue #570)

## 1.26.0

### Bug Fixes
- Java: detect methods in classes with multiple annotations and after annotations with arguments inside a method body. Preserve method and constructor names and scopes in records, nested types, enums, and interfaces (PR #565)
- JavaScript and TypeScript: preserve grouped async arrows and callbacks inside grouped calls and statement blocks. Keep keyword-named object properties and decorated or typed parameters from hiding functions (PR #564)
- TypeScript: distinguish generic calls from generic arrow declarations and recognize a variable named `type` in value expressions (PR #564)
- JSX and TSX: detect arrow functions in render props, children, and attributes. Preserve expressions that follow `#` in element text (PR #564)
- Rust: handle nested block comments so commented-out code stays hidden and following functions are detected (PR #564)

## 1.25.1

### Bug Fixes
- Swift: count each top-level comma of an `if`, `guard` or `while` condition list as a decision, like `&&`, so `guard a, b, c else` and `guard a && b && c else` have the same CCN; commas inside brackets, closures, patterns and generic arguments, and `repeat { } while`, are not counted. A same-line trailing closure stays in the condition (`if items.contains { $0 > 1 }, ready`); a brace that continues on the next line is the body
- Swift: do not count `case` declarations in an enum body as decisions, so enums no longer raise the CCN of the global scope (`-Eoutside`) or of a function declaring a local enum; `case` in a `switch` still counts
- Swift: report a computed property with an implicit getter (`var body: some View { ... }`) and a property initialized by a closure (`let f: (Int) -> Int = { ... }`) as a function named after the property, so their branches no longer count in the global scope; the function starts at the property name. Accessor blocks (`get`, `set`, `willSet`, `didSet`) are still reported as their accessors, and locals inside functions stay with the function
- Swift: count decisions inside string interpolation (`"\(a ? b : c)"`); interpolated expressions are tokenized as code, including nested strings and comments, while literal text, escapes, raw-string delimiters and multiline literals keep their meaning. A literal with interpolation is now reported as several tokens, so token counts for such strings change
- JSX and TSX: element text is text, not code, so words such as `if`/`for` and punctuation such as `?`, `&&` or `;` in children no longer add decisions; `{...}` child and attribute expressions are still analyzed. Element text, including its tags, is reported as text tokens, so token counts for JSX children change. Spread attributes (`{...props}`), hyphenated attribute names (`data-x`, `aria-hidden`) and valueless attributes (`<Chart margin={m} accessibilityLayer>`) are read as attributes, so they no longer end an element early and move the end of the enclosing function. A slash in element text (`At 9% / 11%`) no longer opens a regular expression that runs into the next closing tag
- Rust: read a char literal such as `'C'` as one token, not as the lifetime `'C` followed by a string that swallowed the code up to the next quote, which hid or merged the functions after it; lifetimes and labels are read as before
- Rust: do not count the `||` of a closure without parameters (`unwrap_or_else(|| 0)`, `move || x`) as a logical or; `||` after an expression is still counted
- TypeScript: a template literal type with `${...}` in an `interface` body or an object type alias (``interface O { kind?: Extract<string, `x-${string}`>; }``) no longer ends the declaration at the interpolation's `}`; previously the rest of the file was read as one template string, so every later function was folded into the global scope

## 1.25.0

### New Features
- **Dart** — discover `.dart` files and analyze functions, methods, getters, setters, and constructors with bodies, including expression bodies and `async`/generator modifiers; handle raw and triple-quoted strings, null-safety operators, exception clauses, and switch-expression arms
- **COBOL** — discover `.cbl`, `.cob`, and `.cobol` files in fixed format, report Procedure Division paragraphs as functions, and count core conditional, loop, and selection decisions

### Bug Fixes
- Swift: mask keyword argument labels that have a separate local name (e.g. `func f(for value: Int)`), so they are not counted as control flow (PR #555)
- JavaScript, TypeScript, JSX, and TSX: preserve callback boundaries and CCN when call arguments or object values contain subscripts, including `e(r[0])` and `return {w: [m[n - 1]]}` (issue #524, PR #525)
- JavaScript, TypeScript, JSX, and TSX: end expression-bodied arrows at their enclosing argument, array, or object comma so following object members retain their own functions and metrics (issue #524, PR #525)
- JavaScript, TypeScript, JSX, and TSX: preserve runtime functions across object bodies, ternary branches, multiline expressions, and immediately invoked functions (PRs #531, #533, #534)
- JavaScript and TypeScript: distinguish runtime labeled blocks from type annotations; keep nested type brackets, function-type fields, assertions, and enclosing runtime delimiters from swallowing or inventing functions (issue #524, PR #548)
- JavaScript and TypeScript: preserve arrow and callback parameters, including names containing `_` or `$`, type-keyword names, and empty destructuring slots; exclude TypeScript's `this` receiver from the parameter count and use the same count in text, CSV, HTML, and Checkstyle output (PRs #532, #535, #536, #537)
- JavaScript, TypeScript, JSX, and TSX: count conditions inside nested template interpolations and unspaced ternaries, while keeping optional parameter/member markers and keyword-named properties from adding false decisions (PRs #545, #546, #547)
- JavaScript and TypeScript: distinguish regex literals from division after keywords and arrows, and end line comments at the newline even after a trailing backslash (PRs #528, #544)
- Vue: preserve original source line numbers when filtering script blocks, and recognize TypeScript annotations in typed script blocks
- Python `-ENS`: count nested control structures by indentation, including `async` statements and `match`, without treating comprehensions or conditional expressions as nested statements (PR #527)

### Improvements
- Verify Python 3.8 through 3.14 on Linux and Windows in CI and update the supported-version documentation and package classifiers

## 1.24.3

### Bug Fixes
- TypeScript: preserve function boundaries and NLOC after return type annotations, including adjacent annotated functions (issue #521)
- JavaScript, TypeScript, JSX, and TSX: use balanced scanning for nested template literals so deeper nesting, quoted delimiters, escapes, and comments do not swallow following functions (issue #521)
- TypeScript and TSX: keep ternary colons in conditional expressions from being mistaken for type annotations, preventing crashes in conditional style arrays (issue #523)
- Go: give anonymous function literals stable `anonymous__<n>` names while preserving names for literals assigned to variables; do not report variadic function types or receive-only channels of functions as function literals (PR #522)
- Running `python lizard.py` with an extension that extends the core analyzer, such as `-END`, no longer fails with an `AttributeError`; it now matches the installed `lizard` command

### Improvements
- The core analyzer now lives in the internal `lizard_core` package, one module per responsibility; `lizard` still exposes every name it did before, and `lizard_core` module paths are not a supported import surface

## 1.24.2

### Bug Fixes
- JavaScript, TypeScript, JSX, and TSX: count each `??` and `??=` as +1 CCN; existing scores may decrease (issue #507)
- JavaScript, TypeScript, JSX, and TSX: count each default parameter and destructuring initializer as +1 CCN, including nested defaults; existing scores and threshold warnings may increase (issue #509)
- TypeScript and Swift: stop counting optional chaining as a ternary operator; preserve JavaScript and TypeScript nullish coalescing and ternary metrics (PR #518)
- Swift: stop `.init(`, `self.init(`, `.get()`, `.set(`, variables named `set`, and argument labels such as `init:` from starting phantom functions that swallowed the following functions
- Swift: recognize argument labels such as `init:` and `for:` when a newline or comment separates them from `(` or `,`
- Swift: tokenize `#Preview`, `#expect`, `#available` and other macros so their braces count; compiler directives stay whole lines
- Swift: scan raw, multi-line, and interpolated string literals and nested block comments as single tokens, so braces inside them no longer shift function boundaries
- Swift: do not treat `type` (`.type`, `type(of:)`) as a Go-style type declaration
- Python: preserve parameter counts when defaults or annotations contain nested brackets, commas, lambdas, or f-strings (PR #501)
- Python: parse floor division as an operator and preserve NLOC for triple-quoted string operands and expressions inside f-strings (PR #500)
- Rust: count `let-else` toward cyclomatic complexity
- Fortran: preserve procedure boundaries around modern language constructs
- Go: distinguish function literals from function types, preserve following declarations, and retain declared variable names for typed function literals (PR #512)
- C++: preserve operator names and whitelist matching, and stop `using` declarations from swallowing following functions (PR #511)
- Parallel analysis: close worker pools after completion, failure, or cancellation, and preserve serial fallback when multiprocessing is unavailable (PR #513)
- HTML reports: return a non-zero exit status when functions exceed warning thresholds

### Improvements
- Discover `.hh` files as C/C++ headers (PR #510)

### Documentation
- Clarify README installation, examples, and warning limits

## 1.24.1

### New Features
- **Cognitive Complexity** (`-Ecognitive`) — per-function Cognitive Complexity following SonarSource's specification (structural, hybrid, fundamental and nesting increments; `switch` and logical operator sequences count once; lambdas nest; direct recursion counts), with a `CogC` column, a `--CogC` threshold and a `cognitive_complexity` field for `-s`/`-T`. Implemented as an extension that leaves the language readers and all existing metrics untouched (issue #432)

### Bug Fixes
- Python: preserve function names and signatures for PEP 695 generic functions, including nested type parameter bounds (PR #492)
- Kotlin: correctly finish expression-bodied functions and accessors, including bodies containing `when` expressions (issue #493)
- Rust: count `match` arms toward cyclomatic complexity and handle nested match expressions (issue #494)
- PHP: end trait methods at their closing brace instead of extending them to the end of the trait (issue #498)
- TypeScript and TSX: preserve function boundaries after regex arguments and template interpolations containing quoted backticks (issue #497)
- JavaScript, TypeScript, and TSX: tokenize regex literals containing quotes, escapes, and character classes without swallowing following code (PR #505)

### Documentation
- Document Cognitive Complexity usage, thresholds, and language coverage
- Update contributor guidance and adopt the Open Dough agent workflow skills

## 1.24.0

### New Features
- **Halstead metrics** (`-Ehalstead`) — per-function Halstead volume, difficulty, and effort (issue #464, PR #485)
- **`--no-gitignore`** — analyze all discovered source files even when a `.gitignore` would exclude them (PR #488)
- **PHP** — modern syntax is parsed without false functions (classes, traits, visibility, constructor property promotion, match expressions, arrow functions, union types, named arguments); null-coalescing / nullsafe operators no longer inflate nesting depth (issue #491)

### Bug Fixes
- Java: do not report control structures in a static block as methods (issue #312, PR #489)
- Java: count anonymous classes in field initializers (issue #311, PR #483)
- Java: treat `record` as a contextual keyword in field initializers and method declarations
- Java: parse generic and qualified type names in anonymous classes
- Go: register generic functions with `[...]` type parameters (PR #484)
- CSV: emit columns for extensions that add multiple `FUNCTION_INFO` fields (PR #486)
- Python: count control flow inside f-string interpolations (issue #317, PR #481)
- Script: stop a `#` comment continuing past a trailing backslash (issue #317, PR #482)
- Objective-C: handle nested parentheses in block / function-pointer parameter types (issue #365, PR #480)

## 1.23.0

### New Features
- **Python** — structural pattern matching (`match`/`case`, PEP 634, Python 3.10+) is now counted correctly:
  - Each `case` arm adds +1 to cyclomatic complexity (like an `if`/`elif` branch)
  - `case` guards (`case x if cond:`) count the `if` as a normal condition
  - `case` and `match` used as plain variable names (assignments, attribute access, function calls, subscripts, tuple unpacking, annotated assignments) are not counted — soft-keyword disambiguation via lookahead in `preprocess`
  - `--modified`: an entire `match`/`case` block counts as 1, consistent with `switch`/`case` in C-family languages

### Bug Fixes
- C/C++: stop raw string literals (`R"(…)"`) from swallowing following code in the tokenizer (issue #478, PR #479)

## 1.22.2

### Bug Fixes
- TypeScript: handle function stack correctly when starting a new function (avoids incorrect nesting / metrics)
- Duplicate finder: avoid double-counting overlapping duplicate code ranges (PR #474)

### Security
- Demo Flask app (`index.py`): enable debug only when `FLASK_DEBUG` is set, not by default (PR #475)

## 1.22.1

### Bug Fixes
- TypeScript: prevent `IndexError` when parsing nested template literals (issue #471, PR #472)

## 1.22.0

### Improvements
- **TypeScript, TSX, and JSX** — parsing and metrics are much closer to real code (PRs #467, #468):
  - **TSX/JSX** use the same `TypeScriptStates` path as `.ts` (tokenizer-only layer for JSX), so **class methods** and **CCN** are no longer wrong or double-counted.
  - **Skips** that reduce false functions: `interface { … }` method signatures, `type … =` value types, `abstract` method declarations without bodies; **ES2022** private names `#foo` in tokenization; **smarter parameters** (type keyword noise, commas inside `Map<…>`, etc.).
  - **Class field arrows** (`handleClick = () => {}`) are reported under the **field name** instead of `(anonymous)`; better **call vs definition** and class-body cases (typed fields, `static` / `async` fields, LWC-style `async x =>` fields, `field = CONST.PROP;`, JSX attribute expressions).

## 1.21.7

### Bug Fixes
- Java: treat `record` as a contextual keyword (field and method name `record` are no longer parsed as a record class); track brace depth for field array/object initializers so `= { }` does not end the class body before a `static` block (issue #470)

## 1.21.6

### Improvements
- Release workflow: clarify how PyPI matches trusted publishers (repository owner id, workflow file, environment); add optional `PYPI_API_TOKEN` secret for token-based upload when OIDC is not used

## 1.21.5

### Improvements
- Release workflow: publish to PyPI without a GitHub Environment so trusted publishing matches PyPI’s default GitHub publisher settings (owner, repository, `release.yml`, empty environment name)

## 1.21.4

### Bug Fixes
- Fix Java parsing when a field initializer uses a class literal (`Type.class`), which could mis-parse the next method (e.g. `catch` treated as a method name) (issue #469)
- Fix Java static initializer blocks (`static { ... }`) so control-flow keywords inside the block are not counted as methods (issue #469)
- Fix Java double-brace anonymous classes (`new Foo() {{ ... }}`) so instance-initializer bodies are not parsed as class methods (issue #469)

## 1.21.3

### Bug Fixes
- Fix Java annotations with parenthesized arguments (e.g. `@Transactional(rollbackFor = Exception.class)`) being parsed as methods and corrupting complexity (issue #463)

## 1.21.2

### Bug Fixes
- Fix nesting depth calculation for C++ `else if` chains (issue #418)
  - `else if () {}` is now treated as same nesting level as `if`, not as nested
  - Matches behavior of similar tools and user expectations

## 1.21.1

### Bug Fixes
- Fix Ruby parser hang on %i[] and %I[] symbol array literals (issue #457)
- Fix regex in CodeReader to prevent catastrophic backtracking on multiple question marks after less than sign (issue #459)

### Improvements
- Add script directory to sys.path for running lizard.py from source (issue #460)

## 1.21.0

### New Features
- Add selective metric forgiveness (issue #455)
  - Use `#lizard forgives(length)` to forgive only specific metrics
  - Use `#lizard forgives(length, parameter_count)` for multiple metrics
  - `#lizard forgives` without parentheses continues to forgive all metrics (backward compatible)

### Bug Fixes
- Fix PHP parser incorrectly treating "use function" imports as function declarations (issue #442)
  - PHP parser now correctly ignores function names in "use function" statements
  - Function names are no longer overridden by imported function names
- Fix Java parser incorrectly treating "record" variable names as keywords (issue #453)
  - Java parser now correctly distinguishes between the `record` keyword and variables named "record"
  - Variables named "record" inside method bodies are no longer misinterpreted as class declarations
- Fix C++ lambda parsing state machine issues (issue #443)
  - Fixed lambda capture state incorrectly transitioning to global state instead of parameter parsing
  - Added proper bracket tracking for lambda parameter lists and bodies
  - Improved handling of nested brackets within lambda expressions
  - Added support for lambda qualifiers (mutable, noexcept, constexpr, consteval)
  - Added test case for multiple functions with static_cast expressions

## 1.20.0

### Bug Fixes
- Fix IndexError crash when parsing C++ raw string literals containing braces (issue #451)
  - Added proper tokenization for C++ raw string literals (R"delimiter(content)delimiter")
  - Enhanced lizardns extension with defensive invariant protection
  - Prevents misinterpretation of braces within string literals as structural elements

### Improvements
- Improved robustness of nested structures counting extension
- Better error handling for edge cases in tokenization

## Earlier releases

See [the changelog archive](docs/changelog-archive.md) for versions 1.19.0 and earlier.
