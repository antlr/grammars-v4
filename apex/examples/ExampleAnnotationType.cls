@IsTest(SeeAllData=true)
public class ExampleAnnotationType {
    @TestVisible
    private static final Integer MAX_SIZE = 100;

    @IsTest
    static void testSomething() {
        Test.startTest();
        Integer result = MAX_SIZE + 1;
        System.assertEquals(101, result);
        Test.stopTest();
    }
}
