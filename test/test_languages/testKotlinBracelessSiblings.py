"""Nested structures of Kotlin statements without braces."""
import pytest

from lizard import FileAnalyzer, get_extensions


def test_guards_on_consecutive_lines_are_siblings():
    source = '''
suspend fun ByteReadChannel.skipCrLf() {
    if (readByte() != CR) throw IOException("Expected CR")
    if (readByte() != LF) throw IOException("Expected LF")
}
'''

    assert nested_structures(source) == [('skipCrLf', 1)]


@pytest.mark.parametrize('body', [
    '''
    val notBefore = if (start != -1L) start else now()
    val notAfter = if (end != -1L) end else notBefore + duration
    ''',
    '''
    val port = if (secure) 443
    else 80
    val host = if (local) "localhost"
    else name
    ''',
    '''
    if (secure)
        connect()
    else
        open()
    if (local)
        close()
    ''',
    '''
    for (order in orders) ship(order)
    while (queue.isNotEmpty()) queue.poll()
    for (order in orders)
        bill(order)
    ''',
    '''
    if (secure) return // done
    /* the other case */
    if (local) return
    ''',
    '''
    if (secure) names
        .filter { it.isNotEmpty() }
        .map { it.trim() }
    if (local) close()
    ''',
    '''
    if (secure) ready = first &&
        second
    if (local) count = first
        ?: second
    if (secure) mask = first or
        second
    if (local) close()
    ''',
    '''
    if (secure) connect(
        host,
        port
    )
    if (local) close()
    ''',
    '''
    if (secure) count++
    ++total
    if (local) close()
    ''',
    '''
    if (secure) { connect() } else open()
    if (local) close()
    ''',
    '''
    val port = if (secure) { 443 } else (base + 80)
    if (local) close()
    ''',
    '''
    if (secure) names.asFlow()?.catch { close() }
    if (local) names.asFlow().catch { close() }
    ''',
    '''
    if (secure) return "${
        host
    }:443"
    if (local) return host
    ''',
    '''
    val port = when (scheme) {
        "http" -> if (local) 8080 else 80
        "https" -> if (local) 8443 else 443
        is Custom -> if (local) 1 else 2
        else -> 0
    }
    ''',
    '''
    when (scheme) {
        "http" -> if (local) close()
        else -> open()
    }
    ''',
    '''
    when (scheme) {
        "http" -> { open() }
        else -> if (local) close()
    }
    ''',
    '''
    names.forEach { name ->
        if (name.isEmpty()) return@forEach
        if (local) print(name)
    }
    ''',
    '''
    names.map { name ->
        if (name.isEmpty()) return@map host
        if (local) return@map this@Server to name
        if (secure) return@map null
        if (first) retry@ !second
        if (second) return@map name
        name
    }
    ''',
    '''
    connect(if (secure) 443 else 80, if (local) "localhost" else name)
    if (local) close()
    ''',
    '''
    connect(
        port = if (secure) 443 else ports.get<Int>(host),
        ports = if (secure) emptyMap<String, Int>() else ports,
        host = if (local) "localhost" else name,
    )
    ''',
    '''
    if (secure) print("${host}:${port}")
    if (local) print("""
        ${host}
        local
    """)
    if (secure) close()
    ''',
    '''
    if (secure) return total as List<*>
    if (local) close()
    ''',
    '''
    if (secure) return !!first
    if (local) return name!!
    if (secure) return port()!!
    if (first) return /* the
        default */ host
    if (second) close()
    ''',
    '''
    print(Pair(if (secure) first < second else second < first, if (local) true else false))
    ''',
    '''
    if (secure) names.forEach { print(it) } else if (local) close()
    if (first) names.forEach { print(it) } else { close() }
    if (second) names.forEach { print(it) } else (close())
    ''',
    '''
    val port = if (secure) 443
    else if (local) 8080
    else (base + 80)
    if (first) close()
    ''',
    '''
    connect(if (secure) { 443 } else names.count { it.isEmpty() }, if (local) 1 else (2))
    ''',
    '''
    do names.forEach { print(it) } while (secure)
    ''',
    '''
    do print(host) while (local)
    ''',
    '''
    if (secure) return port++
    if (local) return host as String?
    if (first) return names as List<String>?
    @Suppress("UNUSED") val name = if (second) host else ""
    if (local) close()
    retry@ for (name in names) print(name)
    if (secure) close()
    with(host) { print(this) }
    ''',
    '''
    if (secure) close()
    when {
        local -> if (first) close()
    }
    if (first) close()
    names { if (local) close() }
    ''',
    '''
    if (names.any { it.isEmpty() }) { close() } else { print(names) }
    ''',
    '''
    connect(if (secure) buildMap<@Size(1) Int, Int>() else ports, if (local) 1 else 2)
    ''',
    '''
    connect(if (secure) object : Closer(), Runnable { } else closer, if (local) 1 else 2)
    ''',
])
def test_statements_after_a_body_without_braces_are_siblings(body):
    source = f'fun open() {{{body}}}\nfun close(ready: Boolean) {{ if (ready) stop() }}\n'

    assert nested_structures(source) == [('open', 1), ('close', 1)]


@pytest.mark.parametrize('body', [
    '''
    if (secure)
        if (local) close()
    ''',
    '''
    for (order in orders)
        if (order.paid)
            ship(order)
    ''',
    '''
    for (order in orders) for (item in order) ship(item)
    if (local) close()
    ''',
    '''
    if (secure) count = first +
        if (local) { 1 } else { 2 }
    ''',
    '''
    if (secure) count = first
        ?: if (local) { 1 } else { 2 }
    ''',
    '''
    if (secure) ready = first &&
        if (local) { second } else { third }
    ''',
    '''
    if (secure) mask = first or
        if (local) { 1 } else { 2 }
    ''',
    '''
    if (secure) connect(
        host,
        if (local) 1 else 2
    )
    ''',
    '''
    if (secure) connect(if (first) 1 else 2, if (second) 3 else 4) else open()
    ''',
    '''
    if (secure) names
        .map { it.trim() }
        .forEach { if (it.isEmpty()) close() }
    ''',
    '''
    if (secure) ports = mapOf<String, Int>(if (local) { first } else { second })
    ''',
    '''
    if (secure) connect(names.map { it.trim() }, if (local) 1 else 2)
    ''',
    '''
    if (secure) return """
        host
    """ + if (local) { "local" } else { "" }
    ''',
    '''
    if (secure) print("""
        ${host}
    """ + if (local) "local" else "")
    ''',
    '''
    if (secure) print("${if (local) 1 else 2}")
    ''',
    '''
    if (secure) return "${
        host
    }" + if (local) { ":80" } else { ":443" }
    ''',
    '''
    if (secure) names.forEach {
        if (it.isEmpty()) close()
        if (local) close()
    }
    ''',
    '''
    if (secure) buildMap<List<Int>, String> { if (local) put(listOf(1), host) }
    ''',
    '''
    if (secure) names.forEach()
    { if (local) print(it) }
    ''',
    '''
    if (secure) return port!! or
        if (local) { 1 } else { 2 }
    ''',
    '''
    if (secure) return port()!! or
        if (local) { 1 } else { 2 }
    ''',
    '''
    if (secure) return port `or`
        if (local) { 1 } else { 2 }
    ''',
    '''
    if (secure) return !
        if (local) { first } else { second }
    ''',
    '''
    if (secure) return port /* the
        offset */ + if (local) { 1 } else { 2 }
    ''',
    '''
    if (secure) return object : Closer(first, second), Runnable {
        override val ready = if (local) { 1 } else { 2 }
    }
    ''',
    '''
    if (secure) ports = 0..
        if (local) { 1 } else { 2 }
    ''',
    '''
    if (secure) ports = buildMap<
        List<Int>,
        String
    >(if (local) { 1 } else { 2 })
    ''',
    '''
    if (secure)
        @Suppress("UNCHECKED_CAST")
        for (name in names as List<String>) print(name)
    ''',
    '''
    if (secure)
        @Suppress("UNCHECKED_CAST") @kotlin.Deprecated("", level = first)
        (host as T).close { if (local) close() }
    else open()
    ''',
    '''
    if (secure) return if (local) 1 else 2
    ''',
    '''
    if (secure) return host?.let { if (local) print(it); it.length } ?: if (first) 1 else 2
    ''',
    '''
    if (secure) for (name in names) print(name) else if (local) close() else for (name in names) print(name)
    ''',
    '''
    if (secure) return port++ or
        if (local) { 1 } else { 2 }
    ''',
    '''
    if (secure) return port as Int? to
        if (local) { 1 } else { 2 }
    ''',
    '''
    if (secure) return ports as List<Int>? to
        if (local) { 1 } else { 2 }
    ''',
    '''
    if (secure) buildMap<@Size(1) Int, Int> { if (local) put(1, 2) }
    ''',
    '''
    if (secure) names.forEach()
    retry@ { if (local) print(it) }
    ''',
    '''
    if (secure) names.forEach()
    @Suppress("UNUSED") @Composable { if (local) print(it) }
    ''',
    '''
    if (secure) names.forEach()
    @Suppress("UNUSED") retry@ { if (local) print(it) }
    ''',
    '''
    connect(if (secure) closer else object : Closer({ close() }), Runnable {
        override val ready = if (local) { 1 } else { 2 }
    })
    ''',
])
def test_structures_inside_a_body_without_braces_are_nested(body):
    source = f'fun open() {{{body}}}\nfun close(ready: Boolean) {{ if (ready) stop() }}\n'

    assert nested_structures(source) == [('open', 2), ('close', 1)]


def test_an_expression_body_ends_before_the_next_function():
    source = '''
fun port(secure: Boolean) = if (secure) 443
    else 80
fun host(local: Boolean) = if (local) "localhost" else "example.com"
'''

    assert nested_structures(source) == [('port', 1), ('host', 1)]


def test_an_open_bracket_does_not_reach_the_next_function():
    source = '''
fun open() { if (secure) connect(port( }
fun close(ready: Boolean) { if (ready) stop() }
'''

    assert nested_structures(source) == [('open', 1), ('close', 1)]


def nested_structures(source):
    analyzer = FileAnalyzer(get_extensions(['ns']))
    functions = analyzer.analyze_source_code('server.kt', source).function_list
    return [(function.name, function.max_nested_structures) for function in functions]
