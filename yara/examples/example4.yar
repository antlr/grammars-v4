rule regex_string_rule
{
    strings:
        $re = /md5: [0-9a-fA-F]{32}/
    condition:
        $re
}
