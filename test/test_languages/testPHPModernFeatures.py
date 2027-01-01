import unittest
from .php_helpers import get_php_function_list, php_metrics


class TestPHPModernFeatures(unittest.TestCase):

    def test_attribute_closures_keep_method_scope(self):
        functions = get_php_function_list("""<?php
#[Check(static function () {
    return true;
})]
class ReportController {
    #[Check(static function () {
        return true;
    })]
    public function show(): void {}
}
""")
        self.assertEqual(['ReportController::show'],
                         [f.name for f in functions if f.start_line == 9])

    def test_named_use_argument_keeps_property_hook_scope(self):
        functions = get_php_function_list("""<?php
function label(string $use): string { return $use; }

class StatusLabel {
    public string $text {
        get => label(use: match ($this->status) {
            200 => match ($this->format) {
                'short' => 'OK',
                default => 'Success',
            },
            default => 'Error',
        });
    }

    public function __construct(private int $status, private string $format) {}
    public function display(): string { return $this->text; }
}
""")
        self.assertEqual(['label', 'StatusLabel::__construct', 'StatusLabel::display'],
                         [f.name for f in functions])

    def test_foreach_not_function_and_detects_real_functions(self):
        php_code = '''<?php
class Note {
    public string $text;
    public string $createdAt;

    public function __construct(string $text) {
        $this->text = $text;
        $this->createdAt = date('Y-m-d H:i:s');
    }

    public function toArray(): array {
        return ['text' => $this->text, 'createdAt' => $this->createdAt];
    }

    public static function fromArray(array $data): Note {
        $note = new Note($data['text']);
        $note->createdAt = $data['createdAt'];
        return $note;
    }
}

class NotebookApp {
    private array $notes = [];
    private string $dataFile = 'notes.json';

    public function __construct() {
        $this->loadNotes();
    }

    public function run(): void {
        while (true) {
            $this->printMenu();
            $choice = trim(fgets(STDIN));
            match ($choice) {
                '1' => $this->addNote(),
                '2' => $this->listNotes(),
                '3' => $this->deleteNote(),
                '4' => $this->exitApp(),
                default => print("Invalid choice. Try again.\\n")
            };
        }
    }

    private function printMenu(): void {
        echo "\\n== Notebook CLI App ==\\n";
        echo "1. Add Note\\n";
        echo "2. List Notes\\n";
        echo "3. Delete Note\\n";
        echo "4. Exit\\n";
        echo "Choose an option: ";
    }

    private function addNote(): void {
        echo "Enter your note: ";
        $text = trim(fgets(STDIN));
        if ($text !== '') {
            $note = new Note($text);
            $this->notes[] = $note;
            $this->saveNotes();
            echo "Note added!\\n";
        } else {
            echo "Empty note. Try again.\\n";
        }
    }

    private function listNotes(): void {
        if (empty($this->notes)) {
            echo "No notes available.\\n";
            return;
        }
        echo "\\n== Your Notes ==\\n";
        foreach ($this->notes as $index => $note) {
            echo "[" . ($index + 1) . "] {$note->text} ({$note->createdAt})\\n";
        }
    }

    private function deleteNote(): void {
        $this->listNotes();
        if (empty($this->notes)) return;

        echo "Enter note number to delete: ";
        $input = trim(fgets(STDIN));
        $index = (int)$input - 1;

        if (isset($this->notes[$index])) {
            unset($this->notes[$index]);
            $this->notes = array_values($this->notes); // reindex
            $this->saveNotes();
            echo "Note deleted.\\n";
        } else {
            echo "Invalid note number.\\n";
        }
    }

    private function exitApp(): void {
        echo "Saving and exiting... 👋\\n";
        $this->saveNotes();
        exit(0);
    }

    private function saveNotes(): void {
        $encoded = json_encode(array_map(fn($n) => $n->toArray(), $this->notes), JSON_PRETTY_PRINT);
        file_put_contents($this->dataFile, $encoded);
    }

    private function loadNotes(): void {
        if (file_exists($this->dataFile)) {
            $raw = file_get_contents($this->dataFile);
            $data = json_decode($raw, true);
            $this->notes = array_map(fn($n) => Note::fromArray($n), $data);
        }
    }
}
?>'''
        functions = get_php_function_list(php_code)
        function_names = sorted(f.name for f in functions)

        self.assertIn('Note::__construct', function_names)
        self.assertIn('Note::toArray', function_names)
        self.assertIn('Note::fromArray', function_names)
        self.assertIn('NotebookApp::__construct', function_names)
        self.assertIn('NotebookApp::run', function_names)
        self.assertIn('NotebookApp::printMenu', function_names)
        self.assertIn('NotebookApp::addNote', function_names)
        self.assertIn('NotebookApp::listNotes', function_names)
        self.assertIn('NotebookApp::deleteNote', function_names)
        self.assertIn('NotebookApp::exitApp', function_names)
        self.assertIn('NotebookApp::saveNotes', function_names)
        self.assertIn('NotebookApp::loadNotes', function_names)
        self.assertNotIn('foreach', function_names)

    def test_modern_php8_features(self):
        php_code = '''<?php
        trait Loggable {
            public function log(string $message): void {
                echo date('Y-m-d H:i:s') . ": $message\\n";
            }
        }

        class Product {
            use Loggable;

            public function __construct(
                private string $name,
                private float $price,
                private ?int $stock = null
            ) {
                $this->log("Created new product: $name");
            }

            public function applyDiscount(float $percent): float {
                $calculate = fn($price, $discount) => $price * (1 - $discount/100);
                return $calculate($this->price, $percent);
            }

            public function getDetails(bool $includeStock = false): string|array {
                if ($includeStock) {
                    return [
                        'name' => $this->name,
                        'price' => $this->price,
                        'stock' => $this->stock ?? 'Unknown'
                    ];
                }
                return "{$this->name}: ${$this->price}";
            }

            public function getAvailability(): string {
                return match(true) {
                    $this->stock === null => 'Unknown',
                    $this->stock <= 0 => 'Out of stock',
                    $this->stock < 5 => 'Low stock',
                    $this->stock >= 5 => 'In stock',
                    default => 'Status unknown'
                };
            }

            public function processOrder(int $quantity, bool $express = false): void {
                $this->log(message: "Processing order for {$quantity} x {$this->name}");

                if ($express) {
                    if ($quantity > 10 && $this->stock !== null && $this->stock >= $quantity) {
                        $this->log("Express shipping approved");
                    } else if ($quantity <= 10 || $this->stock === null) {
                        $this->log("Standard shipping applied");
                    }
                }
            }
        }

        $product = new Product(
            name: "PHP 8 Guide",
            price: 29.99
        );
        ?>'''

        functions = get_php_function_list(php_code)
        function_names = sorted(f.name for f in functions)

        self.assertIn('Loggable::log', function_names)
        self.assertIn('Product::__construct', function_names)
        self.assertIn('Product::applyDiscount', function_names)
        self.assertIn('Product::getDetails', function_names)
        self.assertIn('Product::getAvailability', function_names)
        self.assertIn('Product::processOrder', function_names)
        self.assertEqual(6, len(functions))

        match_function = next(f for f in functions if f.name == 'Product::getAvailability')
        self.assertEqual(2, match_function.cyclomatic_complexity)

        process_order = next(f for f in functions if f.name == 'Product::processOrder')
        self.assertEqual(7, process_order.cyclomatic_complexity)

    def test_each_trait_method_ends_at_its_own_brace(self):
        # https://github.com/terryyin/lizard/issues/498
        php_code = (
            "<?php\n"
            "trait T {\n"
            "    public function a() {\n"
            "        return 1;\n"
            "    }\n"
            "    public function b() {\n"
            "        return 2;\n"
            "    }\n"
            "}\n"
        )
        functions = get_php_function_list(php_code)
        self.assertEqual([('T::a', 3, 5), ('T::b', 6, 8)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

    def test_trait_adaptation_scope(self):
        functions = get_php_function_list("""<?php
trait Macroable {
    public function call(string $name): string {
        return $name;
    }
}

class CacheStore {
    use Macroable {
        call as private callMacro;
    }

    public function get(string $key): string {
        return $this->callMacro($key);
    }
}

function defaultStore(): CacheStore {
    return new CacheStore();
}
""")
        self.assertEqual([
            ('Macroable::call', 3, 5),
            ('CacheStore::get', 13, 15),
            ('defaultStore', 18, 20),
        ], [(f.name, f.start_line, f.end_line) for f in functions])

    def test_type_scope_in_namespace(self):
        php_code = """<?php
namespace Cache {
    trait NormalizesKeys {
        public function normalize(string $key): string {
            return strtolower($key);
        }
    }

    TYPE Lookup {
        USE

        public function get(string $key): string {
            return $this->normalize($key);
        }
    }

    function defaultKey(): string {
        return 'cache';
    }
}
"""
        for declaration in ('class', 'trait'):
            for trait_use in ('use NormalizesKeys;', 'use NormalizesKeys { normalize as protected; }'):
                with self.subTest(declaration=declaration, trait_use=trait_use):
                    functions = get_php_function_list(php_code.replace('TYPE', declaration).replace('USE', trait_use))
                    self.assertEqual([
                        ('NormalizesKeys::normalize', 4, 6),
                        ('Lookup::get', 12, 14),
                        ('defaultKey', 17, 19),
                    ], [(f.name, f.start_line, f.end_line) for f in functions])

    def test_match_in_property_hook(self):
        functions = get_php_function_list("""<?php
trait LogsReads {
    public function logRead(): void {}
}

class Order {
    public const string trait = 'catalog';

    public string $status {
        get => match ($this->code()) {
            200 => 'shipped',
            default => 'pending',
        };
    }

    use LogsReads { logRead as private; }

    public function code(): int {
        return 200;
    }
}

function parseStatus(string $value): string {
    return trim($value);
}
""")
        self.assertEqual(['LogsReads::logRead', 'Order::code', 'parseStatus'],
                         [f.name for f in functions])

    def test_type_words_as_arguments(self):
        functions = get_php_function_list("""<?php
function getLabel(string $class, string $trait): string {
    return $class . ':' . $trait;
}

class Metadata {
    public string $label {
        get => getLabel(class: 'cache', trait: 'storage');
    }

    public function display(): string {
        return strtoupper($this->label);
    }
}

function trimLabel(string $label): string {
    return trim($label);
}
""")
        self.assertEqual(['getLabel', 'Metadata::display', 'trimLabel'],
                         [f.name for f in functions])

    def test_nullable_types_are_not_ternaries(self):
        for signature in (
                'function f(?int $id, ?App\\User $user = null): ?User',
                'function f(#[Id] ?int $id, private readonly ?\\App\\User $user)',
                'function f(/* id */ ?int &$id, ?string ...$names) : ?array'):
            with self.subTest(signature=signature):
                self.assertEqual([('f', 1, 0, 0, 0, [])],
                                 php_metrics('<?php ' + signature + ' { return g(); }'))

    def test_ternary_beside_nullable_types(self):
        for ternary in ('$id ? $a : B', '$id ? A : $b', '$this->public ? a($b) : b()',
                        '$id instanceof static ? \\App\\A : $b', '$id[0] ?A: $b'):
            with self.subTest(ternary=ternary):
                nullable, union = (
                    php_metrics('<?php function f(' + type_name + ' $id) { return ' + ternary + '; }')
                    for type_name in ('?int', 'int|null'))
                self.assertEqual(2, nullable[0][1])
                self.assertEqual(union, nullable)
