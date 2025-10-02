##############################################################################
# Universidad Metropolitana                                                  #
# Ciencia de datos para negocios                                             #
# Asignacion 1                                                               #
# Hecho por: Hugo Araujo Jiménez                                             #
# 2025                                                                       #
##############################################################################

# cargamos las librerias necesarias
library(tidyverse)
library(scales)
library(ggthemes)
library(plotly) # para crear plots dinámicos
library(rstudioapi) # para obtener la ruta del script en RStudio

if (rstudioapi::isAvailable()) {
  # si estamos en RStudio, obtenemos la ruta del script y establecemos el working directory
  script_path <- rstudioapi::getSourceEditorContext()$path
  
  if (script_path != "") {
    # Extraemos el directorio (sin el nombre del archivo)
    script_dir <- dirname(script_path)
    # Establecemos el directorio de trabajo a la ubicación del script
    setwd(script_dir)
  }
}

# La ruta del archivo debe ser correcta
file <- "CasoEstudio1.csv"

# definición del data frame
# se utiliza col_type para especificar el tipo de dato por columna y minimizar errores
df <- read_csv(
  file,
  col_type = list("Row ID" = col_integer(),
                  "Order ID" = col_character(),
                  "Order Date" = col_character(),
                  "Ship Date" = col_character(),
                  "Ship Mode" = col_character(),
                  "Customer ID" = col_character(),
                  "Customer Name" = col_character(),
                  "Segment" = col_character(),
                  "Country" = col_character(),
                  "City" = col_character(),
                  "State" = col_character(),
                  "Postal Code" = col_integer(),
                  "Region" = col_character(),
                  "Product ID" = col_character(),
                  "Category" = col_character(),
                  "Sub-Category" = col_character(),
                  "Product Name" = col_character(),
                  "Sales" = col_double()
                  )
)

# vamos a transformar las siguientes columnas a una clase tipo Date
date_cols <- c("Order Date", "Ship Date")

# aplicamos la transformación usando una función map. En base al archivo CSV vemos
# que el formato es dia/mes/año dmy
df <- df %>%
  mutate(
    across(all_of(date_cols), ~ {
      parsed_date <- dmy(.)
      return(parsed_date)
    }, .names = "{.col}_Cleaned") 
    # creamos nuevas columnas temporales para no sobreescribir las originales inmediatamente
  )

# reemplazamos las columnas originales con las limpias
df <- df %>%
  mutate(
    `Order Date` = `Order Date_Cleaned`,
    `Ship Date` = `Ship Date_Cleaned`
  ) %>%
  select(-ends_with("_Cleaned")) # Eliminar las columnas temporales

# algunos valores seran tipo Factor:
df$Segment <- as.factor(df$Segment)
df$Country <- as.factor(df$Country)
df$City <- as.factor(df$City)
df$State <- as.factor(df$State)
df$Region <- as.factor(df$Region)
df$Category <- as.factor(df$Category)
df$`Sub-Category` <- as.factor(df$`Sub-Category`)
df$`Product ID` <- as.factor(df$`Product ID`)
df$`Product Name` <- as.factor(df$`Product Name`)

# Luego de preparar el dataframe, podemos empezar con la solucion

##############################################################################
#--- 1. Vision General. Analisis de estacionalidad --------------------------#
##############################################################################

# se determinara un dataframe de ventas mensuales. Aqui son cruciales los campos de fechas

ventas_mensuales <- df %>%
  # limpiamos los NAs en la fecha si existen. Con esto limpiamos la data
  filter(!is.na(`Order Date`)) %>% 
  # Creamos el campo de mes
  mutate(Order_Month = floor_date(`Order Date`, "month")) %>%
  
  # Agrupamos y sumamos
  group_by(Order_Month) %>%
  summarise(Total_Sales = sum(Sales)) %>%
  ungroup()

# vamos a graficar la tendencia
# el máximo valor de ventas en un mes se usará para formatear la gráfica
max_ventas <- max(ventas_mensuales$Total_Sales, na.rm = TRUE) 

# ahora creamos el objeto plot:
p_ventas_mensuales <- ventas_mensuales %>%
  
  # La gráfica interactiva tendrá un tooltip con texto:
  #mutate(text = paste("Ventas: ", dollar(Total_Sales), "\nMes: ", format(Order_Month, "%b %Y"))) %>%
  ggplot( aes(x = Order_Month, y = Total_Sales)) +
  # agregamos los puntos
  geom_point(aes(alpha = 1 * (Total_Sales / max_ventas),
                 size = 7 * (Total_Sales / max_ventas)),
             colour = "#3333ff") +
  # agregamos la linea de tendencia
  geom_smooth(method="lm",se = FALSE, color = "#aa11ff", linetype = "dashed", linewidth = 0.8) +
  scale_y_continuous(labels = dollar_format()) + 
  # etiquetas y títulos de la gráfica
  labs(
    title = "Tendencia Mensual de Ventas de Superstore Inc.",
    subtitle = "Análisis del crecimiento y estacionalidad a lo largo del tiempo",
    x = "Fecha del Pedido (Mes)",
    y = "Ventas Totales ($)"
  ) +
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),   
    # eliminar las líneas de la cuadrícula (grid lines)
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(),
    # aseguramos que el fondo del gráfico sea blanco puro
    panel.background = element_rect(fill = "white", color = NA) 
  ) +
  guides(size = "none", alpha = "none")

print(p_ventas_mensuales)
ggplot2::ggsave(
  filename = "ventas_mensuales.png",
  plot = p_ventas_mensuales,
  width = 10,  # Ancho en pulgadas (ajustable)
  height = 6,  # Alto en pulgadas (ajustable)
  dpi = 300    # Resolución en DPI (300 es estándar para calidad)
)
# usamos plotly para hacer una gráfica interactiva
p_ventas_mensuales_interactive <- ggplotly(p_ventas_mensuales, tooltip="text")
print(p_ventas_mensuales_interactive)

##-----------------------------------------------------------------------------
## -------- Buscamos una relacion de estacionalidad de las ventas -------------

seasonal_index_df <- ventas_mensuales %>%
  
  # se crean columnas para el año y el mes
  mutate(
    Year = year(Order_Month),
    Month = month(Order_Month, label = TRUE, abbr = FALSE, locale = "es") # mes en nombre completo
  ) %>%
  
  # se agrupa por año para encontrar el máximo de ventas anual
  group_by(Year) %>%
  mutate(
    Max_Yearly_Sales = max(Total_Sales, na.rm = TRUE),
    # se calcula el índice de estacionalidad Venta Mensual / Venta Máxima Anual
    Seasonal_Ratio = Total_Sales / Max_Yearly_Sales
  ) %>%
  ungroup() %>%
  
  # se seleccionan y ordenan las columnas relevantes
  select(Year, Month, Seasonal_Ratio) %>%
  
  # Pivote:
  # creamos una tabla donde las columnas son los meses y las filas son los años.
  pivot_wider(
    names_from = Month,  # Los nombres de las nuevas columnas serán los meses
    values_from = Seasonal_Ratio # Los valores serán el ratio calculado
  ) %>%
  
  # se ordenan las columnas de meses correctamente
  select(Year, enero, febrero, marzo, abril, mayo, junio, julio, agosto, septiembre, octubre, noviembre, diciembre)

# Imprimimos el data frame de índices de estacionalidad
print(seasonal_index_df)

# Ahora haremos una visualización con un mapa de calor
# Transformamos de nuevo a formato largo para el heatmap
seasonal_index_long <- seasonal_index_df %>%
  pivot_longer(
    cols = c(-Year),
    names_to = "Month",
    values_to = "Ratio"
  ) %>%
  # Aseguramos el orden correcto de los meses para la gráfica
  mutate(Month = factor(Month, levels = c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre"))) 

# creamos el Heatmap
p_heatmap <- ggplot(seasonal_index_long, aes(x = Month, y = factor(Year), fill = Ratio)) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_gradient(low = "lightgray", high = "#03fc41", name = "Ratio de Venta\n(Max Anual = 1.0)") +
  labs(
    title = "Índice de Estacionalidad de Ventas (Ratio vs. Máximo Anual)",
    subtitle = "Patrones de venta normalizados por año",
    x = "Mes",
    y = "Año"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p_heatmap)
ggplot2::ggsave(
  filename = "ventas_estacionalidad.png",
  plot = p_heatmap,
  width = 10,  # Ancho en pulgadas (ajustable)
  height = 6,  # Alto en pulgadas (ajustable)
  dpi = 500    # Resolución en DPI (300 es estándar para calidad)
)
##############################################################################
#------------- 2. Analisis geográfico ---------------------------------------#
##############################################################################

# Vamos a agregar las ventas y contar las órdenes por estado
# Analizamos el rendimiento basándonos únicamente en el VOLUMEN DE VENTAS, ya que no tenemos costos...

sales_summary <- df %>%
  group_by(State) %>%
  summarise(
    Total_Sales = sum(Sales, na.rm = TRUE),
    Order_Count = n(),
  ) %>%
  ungroup() %>%
  # Calculamos el porcentaje de contribución de cada estado al total general
  mutate(
    Total_Percentage = Total_Sales / sum(Total_Sales),
    # Ordenamos el estado por ventas totales
    State = fct_reorder(State, Total_Sales)
  )

# Vamos a determinar las ventas Anuales por estado, para luego identificar estados
# con operaciones establecidas recientemente.

sales_by_year_state <- df %>%
  # extraer el año del pedido
  mutate(Order_Year = year(`Order Date`)) %>%
  group_by(State, Order_Year) %>%
  summarise(
    Annual_Sales = sum(Sales, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # Completar los datos faltantes: si un estado no tuvo ventas en un año, 
  # se rellena con 0. Esto es para identificar estados "recientes"
  complete(State, Order_Year, fill = list(Annual_Sales = 0)) %>%
  # Ordenar por estado y año
  arrange(State, Order_Year)

# Para identificar los estados con el PEOR desempeño, propongo excluir del análisis
# aquellos que no tengan ventas antes de 2017. En otras palabras, estoy excluyendo
# estados donde pudiéramos estar operando desde hace poco tiempo, y por lo tanto
# sería injusto compararlos en volumen de ventas

starting_year <- min(year(df$`Order Date`), na.rm = TRUE)
exclusion_years <- c(starting_year, starting_year + 1) # excluyo los primeros dos años

# Si un estado tiene ventas cero en 2015 y 2016, asumo que tiene poco tiempo operando
new_operations_states <- sales_by_year_state %>%
  filter(Order_Year %in% exclusion_years) %>%
  group_by(State) %>%
  # sumamos las ventas de los dos primeros años
  summarise(Sales_Initial_Years = sum(Annual_Sales, na.rm = TRUE)) %>%
  ungroup() %>%
  # Seleccionamos solo aquellos que tuvieron CERO ventas en los dos primeros años
  filter(Sales_Initial_Years == 0) %>%
  pull(State) # Extraemos la lista de nombres de estados

# Filtramos el resumen de ventas para incluir SÓLO estados de operación histórica
historical_sales_summary <- sales_summary %>%
  # excluimos aquellos estados cuyo nombre esté en la lista 'new_operations_states'
  filter(!State %in% new_operations_states)

#Identificación de Zonas Problemáticas (Los 3 Estados con Menor Volumen de Ventas históricas)
# Aplicamos el slice y sort al nuevo dataframe filtrado
lowest_historical_sales_states <- historical_sales_summary %>%
  arrange(Total_Sales) %>% # Ordenamos por Ventas Totales ascendente
  slice(1:3) # Seleccionamos los tres primeros (los de menor volumen)

# Imprimiré esta tabla abajo.
# Ahora, podemos determinar las ventas históricas considerando a todos los estados, para las gráficas

# Identificación de Zonas Problemáticas (Los 3 Estados con Menor Volumen de Ventas)
lowest_sales_states <- sales_summary %>%
  arrange(Total_Sales) %>% # Ordenamos por Ventas Totales ascendente
  slice(1:3) # Seleccionamos los tres primeros (los de menor volumen)

# La tabla se imprimirá por consola al final.

#Para visualización, voy a usar los 10 estados con más ventas
worst_states_summary <- sales_summary %>% arrange(desc(sales_summary$Total_Sales)) %>%
  slice_head(n = 10) 
  
# Mapa de Calor de Ventas (Para identificar Motores vs. Problemas de Alcance)

p_geo_heatmap <- worst_states_summary  %>%
  mutate(text = paste("Ventas: ", dollar(Total_Sales), "\nEstado: ", State, sep = "")) %>%
  ggplot(aes(x = 1, y = State, text = text, fill = Total_Sales)) +
  
  # Usamos geom_tile para crear el mapa de calor (cada estado es un tile)
  geom_tile(color = "white", linewidth = 0.5) +
  
  # escala de color simple
  scale_fill_gradient(
    low = "#f8cfabff",      # Gris Claro para Volumen Bajo
    high = "#fc7a09ff",     # Azul Corporativo para Volumen Alto
    labels = dollar_format(),
    name = "Ventas Totales (USD)"
  ) +
  
  # Etiquetas y Títulos
  labs(
    title = "Volumen de Ventas Totales por Estado",
    subtitle = "El color indica la concentración de las ventas",
    x = "", 
    y = "",
    caption = "Nota: Eje Y ordenado por Ventas Totales"
  ) +
  
  # Tema limpio y ajustes
  theme_minimal() +
  theme(
    axis.text.x = element_blank(), # Quitamos el eje X 
    axis.ticks.x = element_blank(),
    axis.ticks.y =  element_blank(),
    plot.title = element_text(face = "bold")
  )
# usamos plotly para hacer una gráfica interactiva
print(p_geo_heatmap)
ggplot2::ggsave(
  filename = "heatmap_geografico.png",
  plot = p_geo_heatmap,
  width = 10,  # Ancho en pulgadas (ajustable)
  height = 6,  # Alto en pulgadas (ajustable)
  dpi = 500    # Resolución en DPI (300 es estándar para calidad)
)
p_geo_interactivo <- ggplotly(p_geo_heatmap, tooltip="text")
print(p_geo_interactivo)

#-----------------------------------------------------------------------------------------
# Agregación de Ventas y Conteo de Órdenes por Region
sales_summary_region <- df %>%
  group_by(Region) %>%
  summarise(
    Total_Sales = sum(Sales, na.rm = TRUE),
    Order_Count = n()
  ) %>%
  ungroup() %>%
  
  # Convertimos el nombre de la region a factor para ordenar el eje Y en el gráfico
  mutate(Region = fct_reorder(Region, Total_Sales))

# Grafica de barras Ventas por Region

p_sales_regions_bar <- sales_summary_region  %>%
  mutate(text = paste("Ventas: ", dollar(Total_Sales))) %>%
  
  ggplot(aes(x = Region, y = Total_Sales, text=text, fill = Total_Sales )) +
  
  geom_col() +
  
  # reordenamos la región para que la barra más larga esté arriba/izquierda
  scale_x_discrete(limits = rev(levels(factor(sales_summary_region$Region)))) +
  scale_fill_gradient(low="#35b054",
                      high="#03fc41",
                      labels = dollar_format(),
                      name = "Ventas Totales (USD)") +
  # Etiquetas y Títulos
  labs(
    title = "Volumen de Ventas Totales por Region",
    x = "Region", 
    y = "",
    caption = "Nota: Eje Y ordenado por Ventas Totales"
  ) +
  scale_y_continuous(labels = dollar_format()) +
  # Tema limpio y ajustes
  theme_minimal() +
  theme(
    axis.ticks.y =  element_blank(),
    plot.title = element_text(face = "bold"),
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank()
  )

# Imprimir el mapa de calor
print(p_sales_regions_bar)
ggplot2::ggsave(
  filename = "heatmap_regiones.png",
  plot = p_sales_regions_bar,
  width = 10,  # Ancho en pulgadas (ajustable)
  height = 6,  # Alto en pulgadas (ajustable)
  dpi = 500    # Resolución en DPI (300 es estándar para calidad)
)
p_sales_region_interactivo <- ggplotly(p_sales_regions_bar, tooltip="text")
print(p_sales_region_interactivo)

##############################################################################
#------------ 3. Analisis de las categorias ---------------------------------#
##############################################################################

# como no conocemos los costos o margenes de los productos, nos enfocamos en la ventas

category_sales_summary <- df %>%
  group_by(Category) %>%
  summarise(
    Sales = sum(Sales, na.rm = TRUE), # ignoramos los NA
    Order_Count = n()
  ) %>%
  ungroup() %>%
  
  # Convertimos el nombre de la categoría a factor para ordenar el eje en el gráfico
  mutate(Category = fct_reorder(Category, Sales))

# haremos un grafico de barras para mostrar las ventas por categoria
p_category_profit <- category_sales_summary %>%
  mutate(text = paste("Ventas: ", dollar(Sales))) %>%
  ggplot(aes(x = Category, y = Sales, text=text, fill = Sales)) +
  
  geom_col() +
  # reordenamos la región para que la barra más larga esté arriba/izquierda
  scale_x_discrete(limits = rev(levels(factor(category_sales_summary$Category)))) +
  # Usamos una escala de color 
  scale_fill_gradient2(
    low = "#35b054",
    mid = "lightgreen",
    high = "#03fc41",
    midpoint = 775000, # valor hardcoded. TODO: hacer una variable
    labels = dollar_format(),
    name = "Ventas (USD)"
  ) +
  # Texto para mostrar la cantidad de ordenes
  geom_text(
    # Usamos la columna Order_Count
    aes(label = paste(Order_Count," órdenes"), 
        y = Sales * 1.02), 
    size = 4, 
    color = "#333333",
    alpha = 0.8
  ) +
  # Etiquetas y Títulos
  labs(
    title = "Ganancia Total por Categoría Principal",
    subtitle = "Identificación de las categorías que generan pérdidas netas",
    x = "Categoría",
    y = "Ganancia Total ($)"
  ) +
  
  scale_y_continuous(labels = dollar_format()) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 0),
    axis.ticks.x = element_blank(),
    axis.ticks.y =  element_blank(),
    plot.title = element_text(face = "bold"),
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank()
  )
# Guardamos la gráfica
print(p_category_profit)
ggplot2::ggsave(
  filename = "Ventas_categoria.png",
  plot = p_category_profit,
  width = 10,  # Ancho en pulgadas (ajustable)
  height = 6,  # Alto en pulgadas (ajustable)
  dpi = 500    # Resolución en DPI (300 es estándar para calidad)
)

p_sales_categories_interactive <- ggplotly(p_category_profit, tooltip="text")
print(p_sales_categories_interactive)

# --------------------------------------------------------------------------
#  Analisis de subcategoria (Top 3 más rentables y Bottom 3 menos rentables)

# Agregación por Subcategoría
subcategory_profit_summary <- df %>%
  group_by(`Sub-Category`) %>%
  summarise(
    Total_Sales = sum(Sales, na.rm = TRUE),
    Order_Count = n()
  ) %>%
  ungroup() %>%
  arrange(desc(Total_Sales))

# Seleccionamos las 3 mejores y las 3 peores subcategorías para el gráfico
top_bottom_6_subcategories <- bind_rows(
  head(subcategory_profit_summary, 3),    # Top 5 más rentables
  tail(subcategory_profit_summary, 3)     # Bottom 5 menos rentables
) %>%
  # Reordenamos el factor para que aparezca ordenado en el gráfico
  mutate(`Sub-Category` = fct_reorder(`Sub-Category`, Total_Sales))


# vamos a hacer otro grafico de barras
p_subcategory_profit <- top_bottom_6_subcategories %>%
  
  mutate(text = paste("Ventas: ", dollar(Total_Sales),"\nÓrdenes: ", Order_Count)) %>%
  ggplot(aes(x = `Sub-Category`, y = Total_Sales, text = text, fill = Total_Sales)) +
  
  geom_col() +
  scale_fill_gradient2(
    low = "#D62728", high = "#1F77B4", 
    mid = "white",
    midpoint = 60000, # valor hardcoded. TODO: hacer una variable
    labels = dollar_format(),
    name = "Ganancia Total (USD)"
  ) +
  
  # Etiquetas y Títulos
  labs(
    title = "Top 5 y Bottom 5 Subcategorías por Ganancia",
    subtitle = "Muestra los productos más rentables y los que generan la mayor pérdida.",
    x = "Subcategoría",
    y = "Ganancia Total ($)"
  ) +
  
  scale_y_continuous(labels = dollar_format()) +
  theme_minimal() +
  
  # Giramos la coordenada para mejor lectura de las etiquetas
  coord_flip() +
  
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.y = element_text(face = "bold", size = 10)
  )

# guardamos esta otra gráfica
print(p_subcategory_profit)
ggplot2::ggsave(
  filename = "Ventas_subcategoria.png",
  plot = p_subcategory_profit,
  width = 10,  # Ancho en pulgadas (ajustable)
  height = 6,  # Alto en pulgadas (ajustable)
  dpi = 500    # Resolución en DPI (300 es estándar para calidad)
)


p_subcategory_interactive <- ggplotly(p_subcategory_profit, tooltip="text")
print(p_subcategory_interactive)

# --------------------------------------------------------------------------
#  Analisis de subcategoria: categorias con volumen de ventas altos pero
#  con ganancias bajas
#  Usaremos 'Sales' y 'Order_Count' para agrupar las ventas

# Filtramos las subcategorías cuyo precio promedio es menor que el promedio general.
subcategory_sum <- df %>%
  group_by(`Sub-Category`) %>%
  summarise(
    Total_Sales = sum(Sales, na.rm = TRUE),
    Order_Count = n() # Número total de ítems/pedidos, es decir, volumen de rotación física
  ) %>%
  ungroup() %>%
  # calculamos el ratio de Ventas/Unidad para una métrica de precio unitario promedio
  mutate(Sales_Per_Order = Total_Sales / Order_Count) %>%
  arrange(desc(Sales_Per_Order)) # Ordenamos por los productos con menor precio unitario
  
# Añadimos etiquetas para las subcategorías más importantes y las de bajo valor unitario
subcategory_sum <- subcategory_sum %>%
  mutate(
    # Etiquetamos las bottom 5 por volumen
    label = ifelse(Sales_Per_Order %in% tail(Sales_Per_Order, 5), 
                   as.character(`Sub-Category`), 
                   NA_character_)
  )

# Para la visualización haremos un gráfico de dispersión (Scatter Plot)
# El color representa la Venta Promedio por Unidad (el "precio" efectivo)
p_volume_vs_value <- subcategory_sum %>%
  mutate(text = paste("Ventas Promedio: ", dollar(Sales_Per_Order),
                      "\nÓrdenes: ", Order_Count)) %>%
  ggplot(aes(x = Total_Sales,
             y = Order_Count,
             size = Sales_Per_Order,
             color = Sales_Per_Order,
             text = text)) +
  
  geom_point(alpha = 0.7) +
  
  # Añadimos etiquetas para las subcategorías clave
  geom_text(aes(label = label, 
                y = Order_Count * 1.05), 
            size = 3,
            color = "#222222",
            na.rm = TRUE) +
  
  scale_x_continuous(labels = dollar_format()) +
  
  # Escala de color que representa el valor/unidad:
  scale_colour_gradient2(
    low = "#ff0000", # Rojo (Bajo valor unitario - Candidato a ineficiencia)
    high = "#1F77B4",
    mid = "#a177B4",
    midpoint = 800,
    name = "Venta Promedio por Unidad ($)"
  ) +
  
  # Etiquetas y Títulos
  labs(
    title = "Rotación de Unidades vs. Valor Monetario por Subcategoría",
    subtitle = "Identifica subcategorías con alta rotación (eje Y alto) y bajo valor unitario (puntos rojos).",
    x = "Ventas Totales ($) - Retorno Monetario",
    y = "Volumen Total (Número de Unidades/Pedidos)"
  ) +
  
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

# guardamos la gráfica
print(p_volume_vs_value)
ggplot2::ggsave(
  filename = "dispersion_subcategoria.png",
  plot = p_volume_vs_value,
  width = 10,  # Ancho en pulgadas (ajustable)
  height = 6,  # Alto en pulgadas (ajustable)
  dpi = 500    # Resolución en DPI (300 es estándar para calidad)
)
p_sub_volume_interactive <- ggplotly(p_volume_vs_value, tooltip="text")
print(p_sub_volume_interactive)

##############################################################################
#------------ 4. Analisis de los segmentos ----------------------------------#
##############################################################################

# vamos a crear un dataframe donde agrupemos por segmento
segment_summary <- df %>%
  group_by(Segment) %>%
  summarise(
    Total_Sales = sum(Sales, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  # Calculamos el porcentaje que representa cada segmento
  mutate(Total_Percentage = Total_Sales / sum(Total_Sales)) %>%
  # Ordenamos por Venta Total para una visualización clara
  arrange(desc(Total_Sales)) %>%
  mutate(Segment = fct_reorder(Segment, Total_Sales))

# Visualizacion

p_segment<- segment_summary %>%
  
  mutate(text = paste("Ventas: ", dollar(Total_Sales))) %>%
  
  ggplot(aes(x = Segment, y = Total_Sales, text = text, fill = Total_Sales)) +
  
  geom_col() +
  
  # Texto para mostrar el porcentaje
  geom_text(
    # Usamos la columna Total_Percentage
    aes(label = percent(Total_Percentage, accuracy = 0.1),
        y = Total_Sales * 1.04), 
    # Posicionamiento: justo encima de la barra (vjust = -0.5)
    alpha = 0.8,
    size = 4, 
    color = "#333333"
  ) +
  
  # reordenamos el segmento para que la barra más larga esté arriba/izquierda
  scale_x_discrete(limits = rev(levels(segment_summary$Segment))) +
  
  scale_fill_gradient2(
    low = "#a0c9aaff",
    mid = "lightgreen",
    high = "#03fc41",
    # Usamos la media de las ventas como midpoint para diferenciar alto/bajo volumen
    midpoint = mean(segment_summary$Total_Sales), 
    labels = dollar_format(),
    name = "Ventas Totales (USD)"
  ) +
  
  # Etiquetas y Títulos
  labs(
    title = "Contribución de Ventas Totales por Segmento de Cliente",
    subtitle = "Análisis del peso de cada segmento en las ventas globales de la empresa.",
    x = "Segmento",
    y = "Ventas Totales ($)"
  ) +
  
  scale_y_continuous(labels = dollar_format()) +
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold", size = 10),
    # eliminar las líneas de la cuadrícula (grid lines)
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(),
    
    # asegurar que el fondo del gráfico sea blanco puro
    panel.background = element_rect(fill = "white", color = NA) 
  )

print(p_segment)
ggplot2::ggsave(
  filename = "segmentos_clientes.png",
  plot = p_segment,
  width = 10,  # Ancho en pulgadas (ajustable)
  height = 6,  # Alto en pulgadas (ajustable)
  dpi = 500    # Resolución en DPI (300 es estándar para calidad)
)

p_segment_interactive <- ggplotly(p_segment, tooltip="text")
print(p_segment_interactive)

###############################################################################
# ------ Exportamos los graficos ---------------------------------------------#
#-----------------------------------------------------------------------------#

# Exportar el grafico de ventas mensuales
htmlwidgets::saveWidget(
  widget = p_ventas_mensuales_interactive,
  file = "ventas_mensuales.html",
  selfcontained = TRUE
)


# Exportar el grafico de ventas mensuales heatmap
ggplot2::ggsave(
  filename = "ventas_mensuales_heatmap.png",
  plot = p_heatmap,
  width = 10,  # Ancho en pulgadas (ajustable)
  height = 6,  # Alto en pulgadas (ajustable)
  dpi = 300    # Resolución en DPI (300 es estándar para calidad)
)

# Exportar el grafico de ventas geograficas heatmap
htmlwidgets::saveWidget(
  widget = p_geo_interactivo,
  file = "ventas_geo.html",
  selfcontained = TRUE
)

# Exportar el grafico de ventas por region
htmlwidgets::saveWidget(
  widget = p_sales_region_interactivo,
  file = "ventas_region.html",
  selfcontained = TRUE
)

# Exportar el gráfico de Categorías
htmlwidgets::saveWidget(
  widget = p_sales_categories_interactive,
  file = "categorias_ventas.html",
  selfcontained = TRUE
)

# Exportar el gráfico de Sub-Categorías
htmlwidgets::saveWidget(
  widget = p_subcategory_interactive,
  file = "subcategorias_ventas.html",
  selfcontained = TRUE
)

# Exportar el gráfico de rentabilidad Sub-Categorías
htmlwidgets::saveWidget(
  widget = p_sub_volume_interactive,
  file = "subcategorias_rentabilidad.html",
  selfcontained = TRUE
)

#  Exportar el gráfico de Segmentos

htmlwidgets::saveWidget(
  widget = p_segment_interactive,
  file = "Segmento_Ventas.html",
  selfcontained = TRUE
)

#------------------------------------------------------------------
# 
##############################################################################
#------------------- Comentarios Finales :D ---------------------------------#
##############################################################################

#--- Imprimimos la distribución porcentual promedio de ventas por mes
# quiero los mejores y los peores meses

df <- df %>% 
  filter(!is.na(`Order Date`)) %>% 
  mutate(`Order Date` = as.Date(`Order Date`))


# Calculamos las Ventas Mensuales Promedio (a través de los años)
monthly_avg_sales <- df %>%
  # Extraemos el nombre del mes (ej: 'diciembre')
  mutate(Month_Name = factor(
    month(`Order Date`, label = TRUE, abbr = FALSE, locale = "es"),
    # Definimos el orden de los meses para el cálculo
    levels = c("enero", "febrero", "marzo", "abril", "mayo", "junio", 
               "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre"))) %>%
  
  # Agrupamos solo por el mes (combinando todos los años)
  group_by(Month_Name) %>%
  summarise(
    Total_Sales_Sum = sum(Sales, na.rm = TRUE),
    Total_Months = n_distinct(floor_date(`Order Date`, "month"))
  ) %>%
  ungroup() %>%
  
  # Calculamos el promedio de ventas por mes
  mutate(
    Avg_Monthly_Sales = Total_Sales_Sum / Total_Months,
    # Calculamos el porcentaje que representa este mes del total de ventas promedio anual
    Total_Avg_Sales = sum(Avg_Monthly_Sales, na.rm = TRUE)
  ) %>%
  mutate(
    Avg_Monthly_Percentage = Avg_Monthly_Sales / Total_Avg_Sales
  ) %>%
  
  # Ordenamos para identificar el top 3
  arrange(desc(Avg_Monthly_Sales))


# Exportamos los 3 Mejores Meses
top_3_months_data <- monthly_avg_sales %>%
  head(3) %>%
  select(Month_Name, Avg_Monthly_Sales, Avg_Monthly_Percentage)

print("--- TOP 3 Meses de con las mejores ventas en promedio ---")
print(top_3_months_data %>% 
        mutate(
          Avg_Monthly_Sales = dollar(Avg_Monthly_Sales),
          Avg_Monthly_Percentage = percent(Avg_Monthly_Percentage, accuracy = 0.01)
        ))
total_meses <- sum(top_3_months_data$Avg_Monthly_Percentage)
print(paste("En estos meses ocurre un ", total_meses*100,"% del total de ventas"))

# Exportamos los 3 peores Meses
bottom_3_months_data <- monthly_avg_sales %>%
  tail(3) %>%
  select(Month_Name, Avg_Monthly_Sales, Avg_Monthly_Percentage)

bottom_3_months_data <- bottom_3_months_data[rev(seq_len(nrow(bottom_3_months_data))), ]
print("--- TOP 3 Meses de con las peores ventas en promedio ---")
print(bottom_3_months_data %>% 
        mutate(
          Avg_Monthly_Sales = dollar(Avg_Monthly_Sales),
          Avg_Monthly_Percentage = percent(Avg_Monthly_Percentage, accuracy = 0.1)
        ))

#-------------------------------------------------------------------------------
# Imprimimos la tabla de los 3 estados con menor volumen de ventas considernado
# únicamente estados que llevan al menos 4 años operando. # Estos son los de peor desempeño
print("--- 3 Estados con Menor Volumen de Ventas históricas (Zonas de Bajo Alcance) ---")
print(lowest_historical_sales_states %>% 
        mutate(Total_Sales = dollar(Total_Sales),percent(Total_Percentage, accuracy = 0.0001)))

total_estados <- sum(lowest_historical_sales_states$Total_Percentage)
print(paste("Estos estados representan un ", total_estados*100,"% del total de ventas"))

# Imprimimos la tabla de los 3 estados con menor volumen de ventas considerando
# estados con inicio de operaciones reciente
print("--- 3 Estados con Menor Volumen de Ventas (Zonas de Bajo Alcance) ---")
print(lowest_sales_states %>% 
        mutate(Total_Sales = dollar(Total_Sales),percent(Total_Percentage, accuracy = 0.0001)))
