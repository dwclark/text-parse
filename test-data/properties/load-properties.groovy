import java.time.*

final String str = new File(args[0]).text
final Instant start = Instant.now()

100_000.times { i ->
    def reader = new StringReader(str)
    def props = new Properties()
    props.load(reader)
    assert props.size() == 16
}

final Instant end = Instant.now()
println "Total time: ${Duration.between(start, end)}"
