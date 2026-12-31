import java.lang.annotation.ElementType;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;

@Retention(RetentionPolicy.RUNTIME)
@Target({ElementType.METHOD, ElementType.TYPE})
@interface Experimental {
    String value() default "";
}

enum Day {
    MONDAY("Mon"), TUESDAY("Tue"), WEDNESDAY("Wed");

    private final String abbreviation;

    Day(String abbreviation) {
        this.abbreviation = abbreviation;
    }

    public String getAbbreviation() {
        return abbreviation;
    }
}

@Experimental("enum demo")
public class EnumAndAnnotation {
    @Experimental
    public static void main(String[] args) {
        for (Day day : Day.values()) {
            System.out.println(day + " -> " + day.getAbbreviation());
        }

        switch (Day.MONDAY) {
            case MONDAY:
                System.out.println("Start of week");
                break;
            default:
                System.out.println("Other day");
        }
    }
}
