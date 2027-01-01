section Finance;

shared RevenueByMonth = (year as number) as table =>
    let
        Source = Excel.Workbook(File.Contents("C:\reports\finance.xlsx"), null, true),
        Sheet = Source{[Item="Revenue",Kind="Sheet"]}[Data],
        Filtered = Table.SelectRows(Sheet, each [Year] = year),
        Grouped = Table.Group(Filtered, {"Month"}, {{"Total", each List.Sum([Amount]), type number}})
    in
        Grouped;

shared TaxRate = 0.0825;
