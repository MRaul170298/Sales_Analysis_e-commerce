Sales Analysis (e-commerce)
================
Mario Buenavista
August 2025

# Análisis de Ventas de Comercio Electrónico 📊

### **1. Introducción al Proyecto**

Este proyecto tiene como objetivo realizar un análisis completo de los
datos transaccionales de un minorista en línea. El análisis se enfoca en
identificar tendencias de venta, el rendimiento de los productos y el
comportamiento de los clientes para proporcionar información accionable
que ayude a la toma de decisiones estratégicas.

*Dataset y Herramientas*

- Dataset: Online Retail Dataset - El conjunto de datos incluye
  transacciones de una tienda minorista en línea con sede en el Reino
  Unido entre el 01/12/2010 y el 09/12/2011.

*Herramientas*

- R: Utilizado para la limpieza de datos, preprocesamiento y el análisis
  exploratorio. Se usaron las librerías readxl, dplyr y ggplot2.

Tableau: Usado para la creación de visualizaciones interactivas y un
dashboard final.

### **2. Configuración y Limpieza de Datos**

En esta sección, se cargan las librerías necesarias, se importa el
dataset y se realiza la limpieza y el preprocesamiento de los datos para
prepararlos para el análisis.

### 3. Preguntas de Negocio Resueltas

A través de este análisis, se respondieron las siguientes preguntas:

- Tendencias de Venta: ¿Cómo varían las ventas a lo largo del tiempo
  (mensual, trimestral)?

- Productos Clave: ¿Cuáles son los productos que generan la mayor
  cantidad de ingresos y los más vendidos?

- Comportamiento del Cliente: ¿Quiénes son los clientes más valiosos y
  de qué países provienen la mayoría de las ventas?

### 4. Hallazgos y Visualizaciones

Hallazgos Principales:

- Las ventas muestran una clara estacionalidad, con un pico
  significativo en el mes de diciembre.

- El producto más vendido en cantidad es World War 2 Gliders Asstd
  Designs

- El país con el mayor volumen de ventas es Reino Unido, seguido por
  Países Bajos

### 5. Conclusiones y Recomendaciones

Basado en el análisis de datos, se ofrecen las siguientes
recomendaciones:

- Estrategia de Marketing: Enfocar las campañas de marketing en los
  meses previos a la temporada alta (diciembre) para maximizar los
  ingresos.

- Gestión de Inventario: Asegurar un stock suficiente de los productos
  del top 10 para evitar la pérdida de ventas.

- Expansión de Mercado: Analizar a fondo el mercado de los países con
  mayor volumen de ventas para identificar oportunidades de crecimiento
  o mejoras en la logística.

``` r
# Cargar librerías
library(readxl)
library(dplyr)
library(ggplot2)

# Cargar el dataset (asegúrate de que el archivo .xlsx esté en tu directorio de trabajo)
df <- read_excel("C:/Users/mbuenavista/Documents/Online Retail.xlsx")

# Limpieza y preprocesamiento de datos
# Eliminar filas con valores faltantes en CustomerID
df <- df %>%
  na.omit(CustomerID)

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

# Calcular las ventas mensuales
sales_monthly <- df %>%
  group_by(Year, Month) %>%
  summarise(TotalSales = sum(TotalPrice, na.rm = TRUE))

# Generar la gráfica
ggplot(sales_monthly, aes(x = paste(Year, Month), y = TotalSales, group = 1)) +
  geom_line() +
  geom_point() +
  labs(title = "Ventas Totales por Mes",
       x = "Fecha",
       y = "Ventas Totales") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
```

![](Sales-Analysis--e-commerce-_files/figure-gfm/setup-1.png)<!-- -->

``` r
# Calcular los 10 productos más vendidos
top_products_quantity <- df %>%
  group_by(Description) %>%
  summarise(TotalQuantity = sum(Quantity, na.rm = TRUE)) %>%
  arrange(desc(TotalQuantity)) %>%
  top_n(10)

# Generar la gráfica
ggplot(top_products_quantity, aes(x = reorder(Description, TotalQuantity), y = TotalQuantity)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  coord_flip() +
  labs(title = "Top 10 Productos por Cantidad Vendida",
       x = "Producto",
       y = "Cantidad Total Vendida")
```

![](Sales-Analysis--e-commerce-_files/figure-gfm/setup-2.png)<!-- -->

``` r
# Calcular los 10 clientes con mayor gasto
top_customers <- df %>%
  group_by(CustomerID) %>%
  summarise(TotalSpent = sum(TotalPrice, na.rm = TRUE)) %>%
  arrange(desc(TotalSpent)) %>%
  top_n(10)

# Generar la gráfica
ggplot(top_customers, aes(x = reorder(as.factor(CustomerID), TotalSpent), y = TotalSpent)) +
  geom_bar(stat = "identity", fill = "lightgreen") +
  coord_flip() +
  labs(title = "Top 10 Clientes por Gasto",
       x = "ID de Cliente",
       y = "Gasto Total")
```

![](Sales-Analysis--e-commerce-_files/figure-gfm/setup-3.png)<!-- -->

``` r
# Calcular las ventas por país
sales_by_country <- df %>%
  group_by(Country) %>%
  summarise(TotalSales = sum(TotalPrice, na.rm = TRUE)) %>%
  arrange(desc(TotalSales))

# Imprimir la tabla de resultados
print(sales_by_country)
```

    ## # A tibble: 37 × 2
    ##    Country        TotalSales
    ##    <chr>               <dbl>
    ##  1 United Kingdom   6767873.
    ##  2 Netherlands       284662.
    ##  3 EIRE              250285.
    ##  4 Germany           221698.
    ##  5 France            196713.
    ##  6 Australia         137077.
    ##  7 Switzerland        55739.
    ##  8 Spain              54775.
    ##  9 Belgium            40911.
    ## 10 Sweden             36596.
    ## # ℹ 27 more rows

``` r
# Preparar los datos para el gráfico de dona
top_countries <- head(sales_by_country, 10)
other_sales <- sum(sales_by_country$TotalSales[11:nrow(sales_by_country)])

sales_donut <- data.frame(
  Country = c(top_countries$Country, "Otros"),
  TotalSales = c(top_countries$TotalSales, other_sales)
)

sales_donut <- sales_donut %>%
  mutate(
    fraction = TotalSales / sum(TotalSales),
    ymax = cumsum(fraction),
    ymin = c(0, head(ymax, -1))
  )

sales_donut$label <- paste0(sales_donut$Country, ": ", round(sales_donut$fraction * 100), "%")

# Generar el gráfico de dona
ggplot(sales_donut, aes(fill = Country, ymax = ymax, ymin = ymin, xmax = 4, xmin = 3)) +
  geom_rect() +
  coord_polar(theta = "y") +
  xlim(c(2, 4)) +
  labs(title = "Distribución de Ventas por País") +
  theme_void() +
  theme(legend.position = "right") +
  geom_text(aes(label = label, x = 3.5, y = (ymin + ymax) / 2),
            inherit.aes = FALSE,
            size = 3)
```

![](Sales-Analysis--e-commerce-_files/figure-gfm/setup-4.png)<!-- -->
