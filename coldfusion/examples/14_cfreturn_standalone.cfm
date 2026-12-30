<cffunction name="isEven" access="public" returntype="boolean">
    <cfargument name="n" type="numeric" required="true">
    <cfif (arguments.n MOD 2) EQ 0>
        <cfreturn true>
    </cfif>
    <cfreturn false>
</cffunction>
