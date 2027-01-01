import "math"
import "pe"

rule imports_and_pe_condition
{
    condition:
        pe.is_pe and math.MEAN > 7
}
