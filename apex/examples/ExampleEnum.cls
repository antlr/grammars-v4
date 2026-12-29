public class ExampleEnum {
    public enum Season { WINTER, SPRING, SUMMER, FALL }

    public static String describe(Season s) {
        if (s == Season.WINTER) {
            return 'cold';
        } else if (s == Season.SUMMER) {
            return 'hot';
        } else {
            return 'mild';
        }
    }
}
