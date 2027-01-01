public class ExampleSwitchStatement {
    public String describe(Integer dayOfWeek) {
        String result;
        switch on dayOfWeek {
            when 1, 7 {
                result = 'Weekend';
            }
            when 2, 3, 4, 5, 6 {
                result = 'Weekday';
            }
            when null {
                result = 'Unknown';
            }
            when else {
                result = 'Invalid';
            }
        }
        return result;
    }

    public String describeType(Object o) {
        String result;
        switch on o {
            when Account a {
                result = 'Account: ' + a.Name;
            }
            when Contact c {
                result = 'Contact: ' + c.LastName;
            }
            when else {
                result = 'Other';
            }
        }
        return result;
    }
}
