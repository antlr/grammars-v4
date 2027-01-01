<!--- basic cfset examples: literals, arithmetic, string concatenation --->
<cfset x = 5>
<cfset y = x + 10>
<cfset name = "World">
<cfset greeting = "Hello, " & name>
<cfset total = (x + y) * 2>
<cfoutput>#greeting#, total is #total#.</cfoutput>
