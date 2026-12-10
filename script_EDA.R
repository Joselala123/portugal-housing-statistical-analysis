# ==============================================================================
# PROYECTO ESTADISTICA II - ANALISIS EXPLORATORIO DE DATOS (EDA)
# Dataset: portugal_listings_clean.csv
# ==============================================================================

# 1. Carga de librerias necesarias
library(tidyverse)
library(e1071)
library(corrplot)
library(patchwork)
library(scales)
library(knitr)

# 2. Importacion y limpieza inicial
datos <- read_csv("portugal_listings_clean.csv")

# Convertimos tipos de datos del CSV previamente limpiado
datos <- datos %>%
  mutate(
    District = as.factor(District),
    EnergyCertificate = factor(EnergyCertificate, 
                                   levels = c("A+", "A", "B", "B-", "C", "D", "E", "F", "G", "NC", "No Certificate")),
    Parking = factor(Parking, labels = c("No", "Si")),
    Garage = factor(Garage, labels = c("No", "Si")),
    Elevator = factor(Elevator, labels = c("No", "Si")),
    ElectricCarsCharging = factor(ElectricCarsCharging, labels = c("No", "Si"))
  )

# 3. Resumen Estadistico de Variables Cuantitativas
vars_num <- c("Price", "LivingArea", "TotalArea", "ConstructionYear", 
              "NumberOfBedrooms", "NumberOfBathrooms", "NumberOfWC")

tabla_descriptiva <- datos %>%
  select(all_of(vars_num)) %>%
  map_dfr(~ tibble(
    N_Validos = sum(!is.na(.)),
    Faltantes = sum(is.na(.)),
    Media     = mean(., na.rm = TRUE),
    DE        = sd(., na.rm = TRUE),
    Mediana   = median(., na.rm = TRUE),
    IQR       = IQR(., na.rm = TRUE),
    Min       = min(., na.rm = TRUE),
    Max       = max(., na.rm = TRUE),
    Asimetria = e1071::skewness(., na.rm = TRUE)
  ), .id = "Variable")

print(kable(tabla_descriptiva, digits = 2, caption = "Tabla 1: Estadísticas Descriptivas de Variables Numéricas"))

# 4. Tablas de Frecuencias de Variables Categoricas
tabla_distritos <- datos %>%
  count(District, sort = TRUE) %>%
  mutate(Porcentaje = round(n / sum(n) * 100, 2)) %>%
  head(10)

print(kable(tabla_distritos, caption = "Tabla 2: Top 10 Distritos con Mayor Oferta"))


# 5. Visualizaciones Graficas

# --- Estadísticos del Precio Original ---
precio <- datos$Price

media_p   <- mean(precio, na.rm = TRUE)
sd_p      <- sd(precio, na.rm = TRUE)
mediana_p <- median(precio, na.rm = TRUE)
asimetria_p <- skewness(precio, na.rm = TRUE)

cat("--- PRECIO ORIGINAL ---\n")
cat("Media:    ", round(media_p, 2), "\n")
cat("Desv. Est:", round(sd_p, 2), "\n")
cat("Mediana:  ", round(mediana_p, 2), "\n")
cat("Asimetría:", round(asimetria_p, 2), "\n\n")

# --- Estadísticos del Logaritmo del Precio ---
log_precio <- log(datos$Price)

media_lp   <- mean(log_precio, na.rm = TRUE)
sd_lp      <- sd(log_precio, na.rm = TRUE)
mediana_lp <- median(log_precio, na.rm = TRUE)
asimetria_lp <- skewness(log_precio, na.rm = TRUE)

cat("--- LOGARITMO DEL PRECIO ---\n")
cat("Media:    ", round(media_lp, 2), "\n")
cat("Desv. Est:", round(sd_lp, 2), "\n")
cat("Mediana:  ", round(mediana_lp, 2), "\n")
cat("Asimetría:", round(asimetria_lp, 2), "\n")




# Variables binarias y nombres a mostrar
vars_binarias <- c("Garage", "Parking", "ElectricCarsCharging", "Elevator")
nombres_vars  <- c("Garaje (Garage)", "Estacionamiento (Parking)", 
                   "Cargador Eléctrico (EV)", "Ascensor (Elevator)")

# Generar la tabla usando "Si" y el objeto datos
tabla_comodidades <- data.frame(
  Caracteristica = nombres_vars,
  Dispone_n = sapply(vars_binarias, function(v) sum(datos[[v]] == "Si", na.rm = TRUE)),
  Porcentaje = sapply(vars_binarias, function(v) round(mean(datos[[v]] == "Si", na.rm = TRUE) * 100, 2)),
  
  Mediana_Con_Eq = sapply(vars_binarias, function(v) median(datos$Price[datos[[v]] == "Si"], na.rm = TRUE)),
  Mediana_Sin_Eq = sapply(vars_binarias, function(v) median(datos$Price[datos[[v]] == "No"], na.rm = TRUE))
)

# Imprimir en consola con formato
tabla_formateada <- tabla_comodidades %>%
  mutate(
    across(starts_with("Media"), ~ scales::dollar(.x, prefix = "€", big.mark = ","))
  )

knitr::kable(tabla_formateada)



# A. Distribucion del Precio (Original vs Logaritmica)
p1 <- ggplot(datos, aes(x = Price)) +
  geom_histogram(fill = "#2c3e50", color = "white", bins = 40) +
  scale_x_continuous(
    limits = c(1500, 2000000), # Enfoca de 0 a 2 Millones de Euros
    breaks = c(1500, 500000, 1000000, 1500000, 2000000),
    labels = label_dollar(prefix = "€", scale = 1e-3, suffix = "k") # Ej. €500k, €1,000k, €1,500k
  ) +
  labs(
    title = "Distribución del Precio (Propiedades hasta €2M)",
    x = "Precio (EUR)",
    y = "Frecuencia"
  ) +
  theme_minimal()

p2 <- ggplot(datos, aes(x = Price)) +
  geom_histogram(fill = "#2980b9", color = "white", bins = 40) +
  scale_x_log10(labels = label_dollar(prefix = "€")) +
  labs(title = "Distribucion Log-Precio (Escala Log10)", x = "Precio (Escala Log10)", y = "Frecuencia") +
  theme_minimal()

# B. Precio por Distrito (Top 8 Distritos)
top8_distritos <- datos %>%
  count(District, sort = TRUE) %>%
  top_n(8, n) %>%
  pull(District)

p3 <- datos %>%
  filter(District %in% top8_distritos) %>%
  ggplot(aes(x = reorder(District, Price, FUN = median), y = Price, fill = District)) +
  geom_boxplot(outlier.size = 0.8, alpha = 0.7, show.legend = FALSE) +
  scale_y_continuous(labels = label_dollar(prefix = "€", big.mark = ",")) +
  # ylim dentro de coord_flip controla el rango del eje de precios
  coord_flip(ylim = c(0, 2000000)) +
  labs(
    title = "Distribución del Precio por Distrito", 
    x = "Distrito", 
    y = "Precio (€)"
  ) +
  theme_minimal()

resumen_distrito <- datos %>%
  filter(District %in% top8_distritos) %>%
  group_by(District) %>%
  summarise(
    n       = n(),
    Q1      = quantile(Price, 0.25, na.rm = TRUE),
    Mediana = median(Price, na.rm = TRUE),
    Q3      = quantile(Price, 0.75, na.rm = TRUE),
    IQR     = IQR(Price, na.rm = TRUE)
  ) %>%
  arrange(desc(Mediana)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

print(resumen_distrito, n = Inf)



# C. Eficiencia Energetica y Precio
p4 <- datos %>%
  filter(!is.na(EnergyCertificate)) %>%
  ggplot(aes(x = EnergyCertificate, y = Price, fill = EnergyCertificate)) +
  geom_boxplot(outlier.size = 0.5, alpha = 0.7, show.legend = FALSE) +
  scale_y_continuous(
    labels = label_dollar(prefix = "€", big.mark = ",")
  ) +
  # Ajusta los limites aqui (por ejemplo, desde 0 hasta 3,000,000 € para apreciar bien las cajas)
  coord_cartesian(ylim = c(0, 2000000)) +
  labs(
    title = "Precio según Eficiencia Energética", 
    x = "Nivel Energético", 
    y = "Precio (€)"
  ) +
  theme_minimal()


resumen_energia <- datos %>%
  filter(!is.na(EnergyCertificate)) %>%
  group_by(EnergyCertificate) %>%
  summarise(
    n       = n(),
    Q1      = quantile(Price, 0.25, na.rm = TRUE),
    Mediana = median(Price, na.rm = TRUE),
    Q3      = quantile(Price, 0.75, na.rm = TRUE),
    IQR     = IQR(Price, na.rm = TRUE)
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

print(resumen_energia, n = Inf)




# Ensamblar y guardar panel grafico
panel_grafico <- (p1 | p2) / (p3 | p4)
print(panel_grafico)
ggsave("eda_portugal_listings.png", panel_grafico, width = 12, height = 8, dpi = 300)
ggsave("p1.png", p1 , width= 12, height=8,dpi=300)
ggsave("p2.png", p2 , width= 12, height=8,dpi=300)
ggsave("p3.png", p3 , width= 12, height=8,dpi=300)
ggsave("p4.png", p4 , width= 12, height=8,dpi=300)

# 6. Matriz de Correlacion
cor_matrix <- datos %>%
  select(Price, LivingArea, TotalArea, ConstructionYear, NumberOfBedrooms, NumberOfBathrooms) %>%
  cor(use = "pairwise.complete.obs")

corrplot(cor_matrix, method = "color", type = "upper", 
         addCoef.col = "black", tl.col = "black", tl.srt = 45,
         title = "Matriz de Correlaciones de Pearson", mar = c(0,0,2,0))

# ==============================================================================
# GRÁFICOS DE DISPERSIÓN PARA EL MODELO DE REGRESIÓN
# ==============================================================================
library(ggplot2)
library(patchwork)
library(scales)

# Dispersion 1: LivingArea vs Price
g1 <- ggplot(datos, aes(x = LivingArea, y = Price)) +
  geom_point(alpha = 0.25, color = "#2c3e50", size = 1) +
  geom_smooth(method = "lm", color = "#e74c3c", se = FALSE) +
  scale_x_continuous(limits = c(20, 1000), # Enfoca desde 20 m² hasta 1000 m²
                     expand = expansion(mult = c(0.01, 0.02)) # Evita que empiece en 0
                     ) +
  scale_y_continuous(limits = c(1500, 5000000), 
                     labels = label_dollar(prefix = "€"),
                     expand = expansion(mult = c(0.01, 0.02))
                     ) +
  labs(x = "Área Habitable (m²)", y = "Precio (EUR)") +
  theme_minimal()

# Dispersion 2: NumberOfBathrooms vs Price
g2 <- ggplot(datos, aes(x = factor(NumberOfBathrooms), y = Price)) +
  geom_boxplot(fill = "#3498db", alpha = 0.4, outlier.size = 0.5) +
  scale_y_continuous(limits = c(0, 5000000), 
                    labels = label_dollar(prefix = "€")) +
  labs(x = "Número de Baños", y = "Precio (EUR)") +
  theme_minimal()

# Dispersion 3: ConstructionYear vs Price
g3 <- ggplot(datos, aes(x = ConstructionYear, y = Price)) +
  geom_point(alpha = 0.25, color = "#2c3e50", size = 1) +
  geom_smooth(method = "lm", color = "#e74c3c", se = FALSE) +
  scale_y_continuous(limits = c(1500, 5000000), 
                    labels = label_dollar(prefix = "€")) +
  labs(x = "Año de Construcción", y = "Precio (EUR)") +
  theme_minimal()

# Dispersion 4: NumberOfBedrooms vs Price
g4 <- ggplot(datos, aes(x = factor(NumberOfBedrooms), y = Price)) +
  geom_boxplot(fill = "#2ecc71", alpha = 0.4, outlier.size = 0.5) +
  scale_y_continuous(limits = c(0, 5000000), 
                    labels = label_dollar(prefix = "€")) +
  labs(x = "Número de Dormitorios", y = "Precio (EUR)") +
  theme_minimal()


# Unir los 4 graficos en una sola figura de 2x2
panel_dispersion <- (g1 | g2) / (g3 | g4)
print(panel_dispersion)
ggsave("dispersion_predictores.png", panel_dispersion, width = 9, height = 7, dpi = 300)
ggsave("g1.png", g1 , width= 12, height=8,dpi=300)
ggsave("g2.png", g2 , width= 12, height=8,dpi=300)
ggsave("g3.png", g3 , width= 12, height=8,dpi=300)
ggsave("g4.png", g4 , width= 12, height=8,dpi=300)




# ==============================================================================
# GRÁFICOS DE DISPERSIÓN En LoG
# ==============================================================================


# 1. LivingArea vs log(Price)
g1_log <- ggplot(datos, aes(x = LivingArea, y = Price)) +
  geom_point(alpha = 0.2, color = "#2980b9", size = 1) +
  geom_smooth(method = "lm", color = "#c0392b", se = FALSE, linewidth = 0.8) +
  scale_y_log10(labels = label_dollar(prefix = "€")) +
  xlim(0, 1000) +
  labs(x = "Área Habitable (m²)", y = "Precio (Escala Log)") +
  theme_minimal()

# 2. NumberOfBathrooms vs log(Price)
g2_log <- ggplot(datos, aes(x = factor(NumberOfBathrooms), y = Price)) +
  geom_boxplot(fill = "#3498db", alpha = 0.5, outlier.size = 0.4) +
  scale_y_log10(labels = label_dollar(prefix = "€")) +
  labs(x = "Número de Baños", y = "Precio (Escala Log)") +
  theme_minimal()

# 3. ConstructionYear vs log(Price)
g3_log <- ggplot(datos, aes(x = ConstructionYear, y = Price)) +
  geom_point(alpha = 0.2, color = "#2980b9", size = 1) +
  geom_smooth(method = "lm", color = "#c0392b", se = FALSE, linewidth = 0.8) +
  scale_y_log10(labels = label_dollar(prefix = "€")) +
  labs(x = "Año de Construcción", y = "Precio (Escala Log)") +
  theme_minimal()

# 4. NumberOfBedrooms vs log(Price)
g4_log <- ggplot(datos, aes(x = factor(NumberOfBedrooms), y = Price)) +
  geom_boxplot(fill = "#2ecc71", alpha = 0.5, outlier.size = 0.4) +
  scale_y_log10(labels = label_dollar(prefix = "€")) +
  labs(x = "Número de Dormitorios", y = "Precio (Escala Log)") +
  theme_minimal()

# Ensamblar panel 2x2
panel_dispersion_log <- (g1_log | g2_log) / (g3_log | g4_log)
print(panel_dispersion_log)
ggsave("g1_log.png", g1_log , width= 12, height=8,dpi=300)
ggsave("g2_log.png", g2_log , width= 12, height=8,dpi=300)
ggsave("g3_log.png", g3_log , width= 12, height=8,dpi=300)
ggsave("g4_log.png", g4_log , width= 12, height=8,dpi=300)



# Guardar figura
ggsave("dispersion_log_predictores.png", panel_dispersion_log, width = 8, height = 6, dpi = 300)




