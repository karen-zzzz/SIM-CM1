library (DBI)


### MODUL 1 ###
# menghubungkan dengan MySQL 
con1 <- DBI::dbConnect(odbc::odbc(),
               Driver = "MySQL ODBC 8.0 ANSI Driver",
               Server = "127.0.0.1",
               UID = "root",
               PWD = "Krn@#695",
               Port = 3306)

con2 <- DBI::dbConnect(odbc::odbc(),
                       Driver = "MySQL ODBC 8.0 ANSI Driver",
                       Server = "127.0.0.1",
                       Database = "classicmodels",
                       UID = "root",
                       PWD = "Krn@#695",
                       Port = 3306)

# menutup koneksi
dbDisconnect(con1)

# melihat tabel yang ada
dbListTables(con2)

# melihat nama atribut
# dbListFields(nama_koneksi, "nama_tabel")
dbListFields(con2, "customers")

# melihat isi tabel
# dbReadTable(nama_koneksi, "nama_tabel")
dbReadTable(con2, "employees")

### DENGAN QUERY SQL ###
# melihat tabel dalam bentuk dataframe
# dbGetQuery(nama_koneksi, "query")
dbGetQuery(con2, "SHOW TABLES")
dbGetQuery(con2, "SHOW FULL TABLES")
# deskripsi dari tabel
dbGetQuery(con2, "DESCRIBE products")
# melihat isi tabel
dbGetQuery(con2, "SELECT * FROM offices") # dari SQL
dbReadTable(con2, "offices") # dari R

# menampilkan pegawai di Boston
#SELECT CONCAT(firstName,' ',lastName) AS nama_lengkap,city
#FROM employees JOIN offices USING(officeCode)
#WHERE city='Boston'
dbGetQuery(con2,
           "SELECT CONCAT(firstName,' ',lastName) AS nama_lengkap,city FROM
            employees JOIN offices USING(officeCode) WHERE city='Boston'
            ")

### MODUL 2 ###
library(DBI)
con <- DBI::dbConnect(odbc::odbc(),
                      Driver = "MySQL ODBC 8.0 ANSI Driver",
                      Server = "127.0.0.1",
                      Database = "classicmodels",
                      UID = "root",
                      PWD = "Krn@#695", 
                      Port = 3306)

#ambil data dengan query yang sesuai
dt1 <- dbGetQuery(con, "SELECT productline,COUNT(*) AS jumlah FROM products GROUP BY productline")

#kustom tampilan data
dt1$jumlah <- as.numeric(dt1$jumlah)
nilai1 <- round(dt1$jumlah/sum(dt1$jumlah)*100,2)

library(ggplot2) #load library ggplot2

# Create a basic bar
rm(pie)
pie <- ggplot(dt1, aes(x="", y=jumlah, fill=productline)) + geom_bar(stat="identity", width=1)

# Convert to pie (polar coordinates) and add labels
pie <- pie + coord_polar("y", start=0) + geom_text(aes(label = paste0(nilai1, "%")), position = position_stack(vjust = 0.5))

# Add color scale (hex colors)
pie <- pie + scale_fill_manual(values=c("#55DDE0", "#33658A", "#FF00FF", "#2F4858", "#F6AE2D", "#F26419", "#999999"))

# Remove labels and add title
pie <- pie + labs(x = NULL, y = NULL, fill = NULL, title = "Product Line - Market Share")

# Tidy up the theme
pie <- pie + theme_classic() + theme(axis.line = element_blank(),
                                    axis.text = element_blank(),
                                    axis.ticks = element_blank(),
                                    plot.title = element_text(hjust = 0.5, color = "#666666"))
pie

## c o n t o h 1 ##
# total penjualan per lini produk
query2 <- "SELECT pl.productLine, SUM(od.quantityOrdered * od.priceEach) AS totalSales
          FROM productlines pl
          JOIN products p ON pl.productLine = p.productLine
          JOIN orderdetails od ON p.productCode = od.productCode
          GROUP BY pl.productLine"
data2 <- dbGetQuery(con, query2)
data2
# visualisasi bar chart per lini produk
ggplot(data2, aes(x = reorder(productLine, -totalSales), y = totalSales)) +
  geom_bar(stat = "identity", fill = "#B5DAFE", alpha = 0.8) +
  theme_minimal() +
  labs(title = "Total Penjualan per Lini Produk",
       x = "Lini Produk",
       y = "Total Penjualan (USD)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

## c o n t o h 2 ##
# grafik tren penjualan tiap bulan
query3 <- "SELECT DATE_FORMAT(orderDate, '%Y-%m') AS orderMonth,
          SUM(quantityOrdered * priceEach) AS monthlySales
          FROM orders
          JOIN orderdetails ON orders.orderNumber = orderdetails.orderNumber
          GROUP BY orderMonth"
data3 <- dbGetQuery(con, query3)
# visualisasi
ggplot(data3, aes(x = as.Date(paste(orderMonth, '-01', sep = ''),
       format = '%Y-%m-%d'), y = monthlySales)) +
  geom_line(color =  "#B5D") +
  theme_minimal() +
  labs(title = "Tren Penjualan Bulanan",
       x = "Bulan",
       y = "Total Penjualan (USD)")

## c o n t o h 3 ##
# grafik total penjualan yang dihasilkan tiap karyawan
query4 <- "SELECT employees.employeeNumber, employees.firstName, employees.lastName,SUM(orderdetails.quantityOrdered * orderdetails.priceEach) AS totalSales
          FROM employees
          JOIN customers ON employees.employeeNumber = customers.salesRepEmployeeNumber
          JOIN orders ON customers.customerNumber = orders.customerNumber
          JOIN orderdetails ON orders.orderNumber = orderdetails.orderNumber
          GROUP BY employees.employeeNumber"
data4 <- dbGetQuery(con, query4)
# visualisasi
ggplot(data4, aes(x = reorder(paste(firstName, lastName), -totalSales), y = totalSales)) +
  geom_bar(stat = "identity", fill =  "#B5DAFE", alpha = 0.8) +
  theme_minimal() +
  labs(title = "Total Penjualan per Karyawan",
       x = "Karyawan",
       y = "Total Penjualan (USD)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

## c o n t o h 4 ##
# grafik yang merepresentasikan distribusi dari harga produk
query6 <- "SELECT productName, buyPrice
          FROM products"
data6 <- dbGetQuery(con, query6)
# visualisasi
ggplot(data6, aes(x = buyPrice)) +
  geom_histogram(binwidth = 5, fill =  "#B5DAFE", color = "black", alpha = 0.7) +
  theme_minimal() +
  labs(title = "Distribusi Harga Produk",
       x = "Harga Beli (USD)",
       y = "Frekuensi")

#############################
## analisis data sederhana ##
#############################
dt2 <- dbGetQuery(con,
               "SELECT productCode, productName, productLine, buyPrice
               FROM productlines JOIN products USING (productLine)
               JOIN orderdetails USING (productCode)
               WHERE productLine = 'Classic Cars' OR productLine = 'Vintage Cars'
               GROUP BY productCode")
dt2

## uji 2 sampel independen ##
uji1 <- t.test (buyPrice ~ productLine, var.equal=TRUE, data = dt2)
uji1


### LATIHAN ###
## NO 1 ##
# visualisasi jumlah items untuk setiap product scale
no1 <- dbGetQuery(con,
                  "SELECT productScale, COUNT(quantityOrdered) AS JumlahItem
                  FROM products JOIN orderdetails USING (productCode)
                  GROUP BY productScale")
no1
ggplot(no1, aes(x = reorder(productScale, -JumlahItem), y = JumlahItem)) +
  geom_bar(stat = "identity", fill =  "#B5DAFE", alpha = 0.8) +
  theme_minimal() +
  labs(title = "Total Item per Skala Produk",
       x = "Product Scale",
       y = "Total Item") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

## NO 2 ##
# line plot dengan label yang sesuai untuk total payments setiap bulannya pada tahun 2004
no2 <- dbGetQuery(con,
                  "SELECT MONTH(paymentDate) AS month, SUM(amount) AS totalpayments
                  FROM payments
                  WHERE YEAR(paymentDate) = 2004
                  GROUP BY month
                  ORDER BY month
                  ")
no2
library(ggplot2)
ggplot(no2, aes(x = month, y = totalpayments)) +
  geom_line() +
  geom_point() +
  labs(title = "Total Payments per Month in 2004",
       x = "Month",
       y = "Total Payments")

## NO 3 ##
# Buatlah sebuah histogram dengan label yang sesuai untuk nilai (value) dari orders yang diterima dari negara-negara Nordic (Denmark, Finland, Norway, Sweden)!
no3 <- "SELECT quantityOrdered * priceEach AS value
        FROM orderdetails od
        JOIN orders o ON od.orderNumber = o.orderNumber
        JOIN customers c ON o.customerNumber = c.customerNumber
        WHERE c.country IN ('Denmark','Finland','Norway','Sweden')"
no3 <- dbGetQuery(con, no3)
no3

ggplot(no3, aes(x = value)) +
  geom_histogram(fill = "#B5DAFE", color = "black", bins = 30) +
  labs(title = "Histogram Nilai Orders dari Negara Nordic",
       x = "Nilai Order",
       y = "Frekuensi")

## NO 4 ##
# Buatlah sebuah heatmap untuk product lines dan kota-kota di Norway (Norwegian cities)!
no4 <- dbGetQuery(con,
                  "SELECT c.city,
                   p.productLine,
                  SUM(od.quantityOrdered) AS total_quantity
                  FROM customers c
                  JOIN orders o ON c.customerNumber = o.customerNumber
                  JOIN orderdetails od ON o.orderNumber = od.orderNumber
                  JOIN products p ON od.productCode = p.productCode
                  WHERE c.country = 'Norway'
                  GROUP BY c.city, p.productLine
                  ")
no4

library(ggplot2)
ggplot(no4, aes(x = productLine, y = city, fill = total_quantity)) +
  geom_tile() +
  labs(title = "Heatmap of Product Lines vs Norwegian Cities",
       x = "Product Line",
       y = "City",
       fill = "Quantity") +
  theme_minimal()

## NO 5 ##
# Buatlah sebuah parallel coordinates plot untuk product scale, quantity in stock, dan MSRP yang terdapat pada tabel Products!
no5 <- dbGetQuery(con,
                  "SELECT productScale, quantityInStock, MSRP
                  FROM products")
no5

library(ggplot2)
library(tidyr)
library(dplyr)
data_long <- no5 %>%
  pivot_longer(cols = c(quantityInStock, MSRP),
               names_to = "variable",
               values_to = "value")

ggplot(data_long, aes(x = variable, y = value,
                      group = interaction(productScale),
                      color = productScale)) +
  geom_line(alpha = 0.6) +
  theme_minimal() +
  labs(title = "Parallel Coordinates Plot Produk")

## NO 6 ##
# Lakukan uji hipotesis untuk menguji apakah rata-rata nilai transaksi di USA berbeda signifikan dengan di France!
no6 <- dbGetQuery(con,
                  "SELECT c.country,
                   o.orderNumber,
                   SUM(od.priceEach * od.quantityOrdered) AS transaction_value
                  FROM customers c
                  JOIN orders o ON c.customerNumber = o.customerNumber
                  JOIN orderdetails od ON o.orderNumber = od.orderNumber
                  WHERE c.country IN ('USA','France')
                  GROUP BY c.country, o.orderNumber
                  ")
no6
usa <- no6$transaction_value[no6$country == "USA"]
france <- no6$transaction_value[no6$country == "France"]
t.test(usa, france)

## NO 7 ##
# Lakukan uji hipotesis di mana ingin diketahui apakah rata-rata jumlah stok untuk semua produk di kategori 'Classic Cars' adalah 5000 unit!
no7 <- dbGetQuery(con,
                  "SELECT quantityInStock
                  FROM products
                  WHERE productLine = 'Classic Cars'
                  ")
no7
t.test(no7$quantityInStock, mu = 5000)

## NO 8 ##
# Manajemen mencurigai adanya perbedaan signifikan antara harga beli (buyPrice) produk dari vendor 'Highway 66 Mini Classics' dan 'Gearbox Collectibles'. Lakukan uji hipotesis yang sesuai
no8 <- dbGetQuery(con,
                  "SELECT productVendor, buyPrice
                  FROM products
                  WHERE productVendor IN ('Highway 66 Mini Classics','Gearbox Collectibles')
                  ")
no8
vendor1 <- no8$buyPrice[no8$productVendor == "Highway 66 Mini Classics"]
vendor2 <- no8$buyPrice[no8$productVendor == "Gearbox Collectibles"]
t.test(vendor1, vendor2)

## NO 9 ##
# Perusahaan melakukan kampanye promosi. Anda diminta membandingkan total pembelian pelanggan (payments) di bulan Januari 2004 dengan pelanggan yang sama di bulan Januari 2005. Lakukan uji hipotesis yang sesuai
no9 <- dbGetQuery(con,
                  "SELECT a.customerNumber,
                  a.total2004,
                  b.total2005
                  FROM
                 (SELECT customerNumber, SUM(amount) AS total2004
                  FROM payments
                  WHERE YEAR(paymentDate)=2004 AND MONTH(paymentDate)=1
                  GROUP BY customerNumber) a
                  JOIN
                  (SELECT customerNumber, SUM(amount) AS total2005
                  FROM payments
                  WHERE YEAR(paymentDate)=2005 AND MONTH(paymentDate)=1
                  GROUP BY customerNumber) b
                  ON a.customerNumber = b.customerNumber
                  ")
no9

## NO 10 ##
# Ujilah apakah selisih rata-rata antara MSRP dan buyPrice lebih besar dari $40?
no10 <- dbGetQuery(con,
                   "SELECT MSRP, buyPrice
                    FROM products")
diff_price <- no10$MSRP - no10$buyPrice
t.test(diff_price, mu = 40, alternative = "greater")