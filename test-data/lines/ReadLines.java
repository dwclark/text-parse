import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.charset.StandardCharsets;
import java.io.IOException;
import java.time.*;

public class ReadLines {
    public static void main(String[] args) throws IOException {
        final String content = Files.readString(Path.of("largish.txt"), StandardCharsets.UTF_8);
        final Instant begin = Instant.now();
        final int[] copied = new int[1024];
        int lines = 0;
        int copyTo = 0;
        
        for(int count = 0; count < 100_000; ++count) {
            for(int i = 0; i < content.length(); ++i) {
                if(content.charAt(i) == '\n') {
                    ++lines;
                    copyTo = 0;
                }
                else {
                    if(copyTo != copied.length)
                        copied[copyTo++] = (int) content.charAt(i);
                }
            }
        }

        final Instant end = Instant.now();
        System.out.println("Total time: " + Duration.between(begin, end));
    }
}
