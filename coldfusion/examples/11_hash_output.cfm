<cfset price = 19.99>
<cfset quantity = 3>
<p>Unit price: #price#</p>
<p>Quantity: #quantity#</p>
<p>Total: #price * quantity#</p>
<p>Literal hash: ## not an expression ##</p>
<p>Function call: #trim(" padded ")#</p>
