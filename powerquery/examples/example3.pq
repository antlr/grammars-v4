section Query1;

shared GetCustomers = () =>
    let
        Source = Sql.Database("myserver", "MyDatabase"),
        dbo_Customers = Source{[Schema="dbo",Item="Customers"]}[Data]
    in
        dbo_Customers;
