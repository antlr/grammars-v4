<cfquery name="employees" datasource="hr">
    SELECT id, name, department
    FROM employee
    WHERE active = 1
</cfquery>
<table>
<cfloop query="employees">
    <tr>
        <td><cfoutput>#employees.id#</cfoutput></td>
        <td><cfoutput>#employees.name#</cfoutput></td>
        <td><cfoutput>#employees.department#</cfoutput></td>
    </tr>
</cfloop>
</table>
