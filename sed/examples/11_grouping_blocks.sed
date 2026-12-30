# grouping commands with { } and nested addresses
/START/,/END/{
    s/foo/bar/
    /DEBUG/d
    p
}
3,5{
    s/a/b/g
    t
}
