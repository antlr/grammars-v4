public class ExampleSoqlAndCollections {
    public static Map<Id, Account> getAccountsByIndustry(String industry) {
        Map<Id, Account> results = new Map<Id, Account>();
        List<Account> accounts = [SELECT Id, Name, Industry FROM Account WHERE Industry = :industry LIMIT 50];
        for (Account acc : accounts) {
            results.put(acc.Id, acc);
        }
        return results;
    }

    public static Set<String> uniqueNames(List<Account> accounts) {
        Set<String> names = new Set<String>();
        for (Account acc : accounts) {
            names.add(acc.Name);
        }
        return names;
    }
}
