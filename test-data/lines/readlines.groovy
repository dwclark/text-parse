import java.time.*
import groovy.transform.BaseScript
import groovy.transform.CompileStatic

@CompileStatic
abstract class StaticScript extends Script {}

@BaseScript StaticScript baseScript


final String s = new File('largish.txt').text
final Instant start = Instant.now()

int totalLines = 0

100000.times {
    for(int i = 0; i < s.length(); ++i)
        if(s.charAt(i) == (char) '\n')
            ++totalLines
}

final Instant end = Instant.now();
println "Total lines: ${total}"
println "Total time: ${Duration.between(start, end)}"
