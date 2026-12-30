<!--- list loop form of cfloop --->
<cfset fruits = "apple,banana,cherry">
<ul>
<cfloop list="#fruits#" index="fruit" delimiters=",">
    <li><cfoutput>#fruit#</cfoutput></li>
</cfloop>
</ul>
