import java.time.*;

public class IterateChars {
    static final String chars = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ";

    public static void main(String[] args) {
        final StringBuilder sb = new StringBuilder();
        for(int i = 0; i < 1000; ++i)
            sb.append(chars);

        final char[] toTest = sb.toString().toCharArray();
        System.out.println("length of toTest: " + toTest.length);
        final Instant start = Instant.now();
        
        int counter = 0;
        for(int time = 0; time < 500000; ++time) {
            for(int idx = 0; idx < toTest.length; ++idx) {
                if(toTest[idx] == 'k')
                    ++counter;
            }
        }

        final Instant end = Instant.now();
        System.out.println("counter: " + counter);
        System.out.println("time: " + Duration.between(start, end));
    }
}
