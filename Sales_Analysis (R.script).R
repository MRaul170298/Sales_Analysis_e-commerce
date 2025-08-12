# Instalar y cargar librerías
install.packages("readxl")
install.packages("dplyr")
install.packages("ggplot2")

library(readxl)
library(dplyr)
library(ggplot2)
#------------------------------------------------------------------------------------------

# Cargar el dataset (asegúrate de que el archivo .xlsx esté en tu directorio de trabajo)
df <- read_excel("Online Retail.xlsx")

#------------------------------------------------------------------------------------------
# Inspeccionar la estructura y los valores faltantes
str(df)
summary(df)
#------------------------------------------------------------------------------------------

# Eliminar filas con valores faltantes en CustomerID
df <- df %>%
  na.omit(CustomerID)

df$CustomerID
length(df$CustomerID)

# Convertir la columna InvoiceDate a formato de fecha y hora
df$InvoiceDate <- as.POSIXct(df$InvoiceDate, format = "%Y-%m-%d %H:%M:%S")

# Calcular el total de ventas por fila
df <- df %>%
  mutate(TotalPrice = Quantity * UnitPrice)

# Crear columnas adicionales para el análisis de tiempo
df <- df %>%
  mutate(Year = format(InvoiceDate, "%Y"),
         Month = format(InvoiceDate, "%m"),
         Day = format(InvoiceDate, "%d"),
         Hour = format(InvoiceDate, "%H"))

# 📈 Tendencias de ventas mensuales
sales_monthly <- df %>%
  group_by(Year, Month) %>%
  summarise(TotalSales = sum(TotalPrice, na.rm = TRUE))

ggplot(sales_monthly, aes(x = paste(Year, Month), y = TotalSales, group = 1)) +
  geom_line() +
  geom_point() +
  labs(title = "Ventas Totales por Mes",
       x = "Fecha",
       y = "Ventas Totales") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# 🛍️ Top 10 productos más vendidos por cantidad
top_products_quantity <- df %>%
  group_by(Description) %>%
  summarise(TotalQuantity = sum(Quantity, na.rm = TRUE)) %>%
  arrange(desc(TotalQuantity)) %>%
  top_n(10)

ggplot(top_products_quantity, aes(x = reorder(Description, TotalQuantity), y = TotalQuantity)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  coord_flip() +
  labs(title = "Top 10 Productos por Cantidad Vendida",
       x = "Producto",
       y = "Cantidad Total Vendida")

# 💰 Top 10 clientes por gasto
top_customers <- df %>%
  group_by(CustomerID) %>%
  summarise(TotalSpent = sum(TotalPrice, na.rm = TRUE)) %>%
  arrange(desc(TotalSpent)) %>%
  top_n(10)

ggplot(top_customers, aes(x = reorder(as.factor(CustomerID), TotalSpent), y = TotalSpent)) +
  geom_bar(stat = "identity", fill = "lightgreen") +
  coord_flip() +
  labs(title = "Top 10 Clientes por Gasto",
       x = "ID de Cliente",
       y = "Gasto Total")

# Análisis de ventas por país
sales_by_country <- df %>%
  group_by(Country) %>%
  summarise(TotalSales = sum(TotalPrice, na.rm = TRUE)) %>%
  arrange(desc(TotalSales))

print(sales_by_country)


# 1. Asegúrate de que sales_by_country esté ordenado de mayor a menor
sales_by_country <- sales_by_country %>%
  arrange(desc(TotalSales))

# 2. Seleccionar los top 10 países y agrupar el resto como 'Otros'
top_countries <- head(sales_by_country, 10)
other_sales <- sum(sales_by_country$TotalSales[11:nrow(sales_by_country)])

sales_donut <- data.frame(
  Country = c(top_countries$Country, "Otros"),
  TotalSales = c(top_countries$TotalSales, other_sales)
)

# 3. Calcular el porcentaje y las posiciones de las etiquetas
sales_donut <- sales_donut %>%
  mutate(
    fraction = TotalSales / sum(TotalSales),
    ymax = cumsum(fraction),
    ymin = c(0, head(ymax, -1))
  )

# 4. Crear etiquetas para la gráfica (país y porcentaje)
sales_donut$label <- paste0(sales_donut$Country, ": ", round(sales_donut$fraction * 100), "%")



ggplot(sales_donut, aes(fill = Country, ymax = ymax, ymin = ymin, xmax = 4, xmin = 3)) +
  geom_rect() +
  coord_polar(theta = "y") +
  xlim(c(2, 4)) +
  labs(title = "Distribución de Ventas por País") +
  theme_void() + # Elimina todos los elementos del tema
  theme(legend.position = "right") +
  geom_text(aes(label = label, x = 3.5, y = (ymin + ymax) / 2),
            inherit.aes = FALSE,
            size = 3)