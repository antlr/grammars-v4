rule for_loop_over_strings
{
    strings:
        $a = "one"
        $b = "two"
        $c = "three"
    condition:
        for any of ($a, $b, $c) : ( $ )
}
