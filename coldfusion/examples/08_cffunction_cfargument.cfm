<cffunction name="greet" access="public" returntype="string" output="false">
    <cfargument name="firstName" type="string" required="true">
    <cfargument name="lastName" type="string" required="false" default="">
    <cfset fullName = firstName & " " & lastName>
    <cfreturn fullName>
</cffunction>
<cfoutput>#greet("Ada", "Lovelace")#</cfoutput>
