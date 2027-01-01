public virtual with sharing class ExampleWithSharing {
    public virtual void doWork() {
        for (Integer i = 0; i < 10; i++) {
            if (Math.mod(i, 2) == 0) {
                continue;
            }
            System.debug(i);
        }
    }

    public class InnerHelper {
        public Integer multiply(Integer a, Integer b) {
            return a * b;
        }
    }
}
