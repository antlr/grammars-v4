SELECT oi.unit_price * oi.quantity AS line_val,
       o.order_id,
       p.product_name,
       c.cust_email
FROM oe.order_items oi
JOIN TO ONE (
    oe.orders o,
    oe.product_information p ON oi.product_id = p.product_id
    INNER JOIN oe.customers c ON o.customer_id = c.customer_id
)
ORDER BY o.order_id, oi.line_item_id;

SELECT o.order_id, s.shipment_id
FROM oe.orders o
JOIN oe.order_items oi ON oi.order_id = o.order_id
JOIN TO ONE oe.shipments s ON s.order_id = o.order_id;
