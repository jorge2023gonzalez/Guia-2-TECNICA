--cuantos empleados trabajan en total en la compañia

SELECT COUNT(*) AS Total_Empleados
FROM employees;

---cuantos clientes estan registrados por cada pais
SELECT 
    country AS Pais,
    COUNT(*) AS Cantidad_Clientes
FROM customers
GROUP BY country
ORDER BY Cantidad_Clientes DESC;

---cual es el precio sugerido MSRP mas alto y mas bajo de todo el catalogo
SELECT 
    MAX(MSRP) AS MSRP_Mas_Alto,
    MIN(MSRP) AS MSRP_Mas_Bajo
FROM products;

---de cuanto fue el cheque de mayor valor que se recibio en la historia de la empresa
SELECT 
    p.checkNumber AS Numero_Cheque,
    c.customerName AS Cliente,
    p.paymentDate AS Fecha_Pago,
    p.amount AS Valor_Cheque
FROM payments p
INNER JOIN customers c ON p.customerNumber = c.customerNumber
ORDER BY p.amount DESC
LIMIT 1;

---en que fecha exacta se recibio el primer pedido (la orden mas antigua) en la tienda
SELECT 
    o.orderNumber AS Numero_Orden,
    o.orderDate AS Fecha_Primer_Pedido,
    c.customerName AS Cliente,
    o.status AS Estado
FROM orders o
INNER JOIN customers c ON o.customerNumber = c.customerNumber
ORDER BY o.orderDate ASC
LIMIT 1;

---cuantas unidades de un producto suele pedir un cliente en cada linea de orden
SELECT 
    ROUND(AVG(quantityOrdered), 2) AS Promedio_Unidades_Por_Linea,
    MIN(quantityOrdered) AS Minimo_Unidades,
    MAX(quantityOrdered) AS Maximo_Unidades
FROM orderdetails;

---obten la lista de todos los clientes y ordenelos alfabeticamente por su nombre de la A a la Z
SELECT 
    customerNumber AS ID_Cliente,
    customerName AS Nombre_Cliente,
    contactFirstName AS Nombre_Contacto,
    contactLastName AS Apellido_Contacto,
    country AS Pais
FROM customers
ORDER BY customerName ASC;

---cual es el precio minimo, maximo y promedio de los productos.
--- pero separado por cada linea de producto ademas se deben ignorar las categorias baratas 
---solo ver la que promedien mas de 45 dolares
---y ordenar el reporte de la mas cara a la mas barata
SELECT 
    productLine AS Linea_Producto,
    MIN(buyPrice) AS Precio_Minimo,
    MAX(buyPrice) AS Precio_Maximo,
    ROUND(AVG(buyPrice), 2) AS Precio_Promedio
FROM products
GROUP BY productLine
HAVING AVG(buyPrice) > 45
ORDER BY Precio_Promedio DESC;

---se necesita un reporte financiero todo sonre los habitos de pago de cada cliente
--cuantas veces a pagado, cuanto dinero a dejado en total, pago promedio, pago mas alto y bajo
--enfocarse en los clientes recurrentes, solo filtrar los de mas de 2 pagos realizados
SELECT 
    c.customerNumber AS ID_Cliente,
    c.customerName AS Nombre_Cliente,
    COUNT(p.checkNumber) AS Cantidad_Pagos,
    SUM(p.amount) AS Total_Pagado,
    ROUND(AVG(p.amount), 2) AS Pago_Promedio,
    MAX(p.amount) AS Pago_Mas_Alto,
    MIN(p.amount) AS Pago_Mas_Bajo
FROM payments p
INNER JOIN customers c ON p.customerNumber = c.customerNumber
GROUP BY c.customerNumber, c.customerName
HAVING COUNT(p.checkNumber) > 2
ORDER BY Total_Pagado DESC;

---evaluar la rentabilidad y el volumen de ordenes por cada orden de venta, contar cuantos tipos de producto diferente hay
--sumar el total de piezas fisicas compradas y ver el precio promedio, maximo y minimo de los articulos de esa orden
--solo interesan las ordenes mayoristas es decir aquellas donde la suma de piezas supere las 500 piezas
SELECT 
    orderNumber AS Numero_Orden,
    COUNT(DISTINCT productCode) AS Tipos_Productos_Diferentes,
    SUM(quantityOrdered) AS Total_Piezas_Compradas,
    ROUND(AVG(priceEach), 2) AS Precio_Promedio_Articulo,
    MAX(priceEach) AS Precio_Maximo_Articulo,
    MIN(priceEach) AS Precio_Minimo_Articulo
FROM orderdetails
GROUP BY orderNumber
HAVING SUM(quantityOrdered) > 500
ORDER BY Total_Piezas_Compradas DESC;


----EJECICIOS JOIN-------

---inventario que no se esta vendiendo
SELECT 
    p.productCode AS Codigo_Producto,
    p.productName AS Nombre_Producto,
    p.productLine AS Categoria,
    p.quantityInStock AS Cantidad_En_Inventario
FROM products p
LEFT JOIN orderdetails od ON p.productCode = od.productCode
WHERE od.productCode IS NULL;

---identificar a los clientes que estan registrados en la base de datos pero que jamas han echo un pago
SELECT 
    c.customerNumber AS ID_Cliente,
    c.customerName AS Nombre_Cliente,
    c.contactFirstName AS Nombre_Contacto,
    c.contactLastName AS Apellido_Contacto,
    c.country AS Pais
FROM customers c
LEFT JOIN payments p ON c.customerNumber = p.customerNumber
WHERE p.customerNumber IS NULL;

---reconstruir una factura completa cruzando la orden, el detalle de lo que se compro, y el nombre del producto
SELECT 
    o.orderNumber AS Numero_Orden,
    o.orderDate AS Fecha_Orden,
    p.productName AS Nombre_Producto,
    od.quantityOrdered AS Cantidad_Comprada,
    od.priceEach AS Precio_Cobrado,
    (od.quantityOrdered * od.priceEach) AS Subtotal_Linea
FROM orders o
INNER JOIN orderdetails od ON o.orderNumber = od.orderNumber
INNER JOIN products p ON od.productCode = p.productCode
ORDER BY o.orderNumber ASC, od.orderLineNumber ASC;

---el equipo de marketing quiere lanzar una campaña publicitaria separada por cada categoria de produnto en cada una de las ciudades
--necesitan una lista de todas las combinaciones posibles para asignar presupuestos
SELECT 
    pl.productLine AS Categoria_Producto,
    o.city AS Ciudad_Oficina,
    o.country AS Pais_Oficina
FROM productlines pl
CROSS JOIN offices o
ORDER BY pl.productLine ASC, o.city ASC;

---el equipo de logistica quiere un reporte de las ordenes que ya fueron enviadas necesita saber el nombre del cliente
--y desde que ciudad opera la oficina que cerro el trato
SELECT 
    o.orderNumber AS Numero_Orden,
    o.orderDate AS Fecha_Orden,
    o.shippedDate AS Fecha_Envio,
    c.customerName AS Nombre_Cliente,
    CONCAT(e.firstName, ' ', e.lastName) AS Vendedor_Asignado,
    ofc.city AS Ciudad_Oficina_Vendedor
FROM orders o
INNER JOIN customers c ON o.customerNumber = c.customerNumber
INNER JOIN employees e ON c.salesRepEmployeeNumber = e.employeeNumber
INNER JOIN offices ofc ON e.officeCode = ofc.officeCode
WHERE o.status = 'Shipped'
ORDER BY o.orderNumber DESC;

