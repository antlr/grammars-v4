rule string_modifiers
{
    strings:
        $a = "case" nocase
        $b = "wide" wide
        $c = "ascii" ascii
        $d = "full" fullword
        $e = "xor" xor
    condition:
        all of them
}
