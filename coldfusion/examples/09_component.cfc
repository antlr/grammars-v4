<cfcomponent displayname="Calculator">
    <cffunction name="add" access="public" returntype="numeric">
        <cfargument name="a" type="numeric" required="true">
        <cfargument name="b" type="numeric" required="true">
        <cfreturn arguments.a + arguments.b>
    </cffunction>
    <cffunction name="multiply" access="public" returntype="numeric">
        <cfargument name="a" type="numeric" required="true">
        <cfargument name="b" type="numeric" required="true">
        <cfreturn arguments.a * arguments.b>
    </cffunction>
</cfcomponent>
