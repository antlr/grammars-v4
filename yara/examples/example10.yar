rule first_rule
{
    strings:
        $a = "alpha"
    condition:
        $a
}

rule second_rule
{
    strings:
        $b = "beta"
    condition:
        $b and first_rule
}
