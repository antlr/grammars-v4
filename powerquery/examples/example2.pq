let
    Source = Csv.Document(File.Contents("C:\data\sales.csv")),
    Promoted = Table.PromoteHeaders(Source),
    Filtered = Table.SelectRows(Promoted, each [Amount] > 100)
in
    Filtered
