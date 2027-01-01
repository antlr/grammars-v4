<!DOCTYPE html>
<html>
<head>
    <title>Mixed markup example</title>
</head>
<body>
    <cfset items = "one,two,three">
    <ul class="list">
    <cfloop list="#items#" index="item">
        <li><cfoutput>#item#</cfoutput></li>
    </cfloop>
    </ul>
    <div id="footer">
        <cfif isDefined("items")>
            <span>Items were defined.</span>
        </cfif>
    </div>
</body>
</html>
