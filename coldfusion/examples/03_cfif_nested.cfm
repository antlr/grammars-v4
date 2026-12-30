<cfset loggedIn = true>
<cfset isAdmin = false>
<cfif loggedIn EQ true>
    <cfif isAdmin EQ true>
        <p>Welcome, administrator.</p>
    <cfelse>
        <p>Welcome, user.</p>
    </cfif>
<cfelse>
    <p>Please log in.</p>
</cfif>
