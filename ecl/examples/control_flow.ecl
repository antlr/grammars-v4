MyDate := IF(ValidDate(Trades.trd_dopn), Trades.trd_dopn, 0);

MyTrades := IF(person.per_sex = 'Male',
     Trades(trd_bal < 100),
     Trades(trd_bal > 1000));

Attr01 := MAP(EXISTS(Person(Person.EyeColor = 'Blue')) => 1,
              EXISTS(Person(Person.Haircolor = 'Brown')) => 2,
              3);

MyTrades2 := MAP(rms.rms14 >= 93 => trades(trd_bal >= 10000),
                rms.rms14 >= 2 => trades(trd_bal >= 2000),
                Trades);

MyExp := 1 + 2;
MyChoice := CASE(MyExp, 1 => 9, 2 => 8, 3 => 7, 4 => 6, 5);

MyRecSet := CASE(MyExp, 1 => Person(state = 'FL'),
    2 => Person(state = 'GA'),
    3 => Person(state = 'MA'),
    person);

Accept := WHICH(Person.per_first_name = 'Fred', Person.per_first_name = 'Sue');

StateCapitol(STRING2 state) :=
          CASE(state, 'FL' => 'Tallahassee', 'Unknown');
