<!--- tag syntax is the primary focus of this grammar; this example shows
      that a <cfscript> block (the later, curly-brace script dialect) is
      at least recognized and skipped as an opaque block --->
<cfset beforeScript = "tag syntax before">
<cfscript>
    // this is CFScript, the curly-brace dialect; its contents are not
    // parsed by this grammar, only recognized as a block
    x = 1 + 2;
    if (x > 2) {
        y = "big";
    } else {
        y = "small";
    }
</cfscript>
<cfset afterScript = "tag syntax after">
<cfoutput>#beforeScript# / #afterScript#</cfoutput>
