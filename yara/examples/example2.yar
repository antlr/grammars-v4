import "pe"

rule simple_text_string
{
    strings:
        $a = "hello world"
    condition:
        $a
}
