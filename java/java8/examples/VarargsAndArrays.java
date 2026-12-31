public class VarargsAndArrays {

    static int sum(int... numbers) {
        int total = 0;
        for (int n : numbers) {
            total += n;
        }
        return total;
    }

    static void printAll(String label, Object... args) {
        System.out.print(label + ": ");
        for (Object arg : args) {
            System.out.print(arg + " ");
        }
        System.out.println();
    }

    public static void main(String[] args) {
        int[] a = {1, 2, 3, 4, 5};
        int[][] matrix = new int[3][3];
        for (int i = 0; i < matrix.length; i++) {
            for (int j = 0; j < matrix[i].length; j++) {
                matrix[i][j] = i * j;
            }
        }

        System.out.println(sum(a));
        System.out.println(sum(1, 2, 3));
        printAll("values", 1, "two", 3.0);

        String[] names = new String[]{"a", "b", "c"};
        for (String name : names) {
            System.out.println(name);
        }
    }
}
