global private rule modifiers_and_tags : Malware Trojan
{
    strings:
        $a = "payload"
    condition:
        $a
}
