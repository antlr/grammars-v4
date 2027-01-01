<cfset score = 85>
<cfif score GTE 90>
    <cfoutput>Grade: A</cfoutput>
<cfelseif score GTE 80>
    <cfoutput>Grade: B</cfoutput>
<cfelseif score GTE 70>
    <cfoutput>Grade: C</cfoutput>
<cfelse>
    <cfoutput>Grade: F</cfoutput>
</cfif>
