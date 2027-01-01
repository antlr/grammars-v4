<cfquery name="orders" datasource="shop">
    SELECT customer, product, amount FROM orders
</cfquery>
<cfoutput query="orders">
    <p>#customer# bought #product# for ##amount: #amount#</p>
</cfoutput>
