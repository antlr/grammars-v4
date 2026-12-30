rule hex_string_rule
{
    strings:
        $hex = { E2 34 A1 C8 23 FB }
    condition:
        $hex
}
