casas <- read.csv(
  "portugal_listings_clean.csv",
  fileEncoding = "UTF-8"
)

casas$District <- as.factor(casas$District)
casas$EnergyCertificate <- as.factor(casas$EnergyCertificate)

modelo_log <- lm(
  log(Price) ~ LivingArea +
    ElectricCarsCharging +
    NumberOfBedrooms +
    NumberOfBathrooms +
    ConstructionYear +
    Parking +
    Garage +
    Elevator +
    District +
    EnergyCertificate,
  data = casas
)

summary(modelo_log)
plot(modelo_log, which = 1, col = adjustcolor("black", alpha.f = 0.75))


# Visualización de la distribución marginal del logaritmo del precio (no de los residuos)
library(ggplot2)

media_log <- mean(log(casas$Price), na.rm = TRUE)
sd_log <- sd(log(casas$Price), na.rm = TRUE)

ggplot(casas, aes(x = log(Price))) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 30,
    fill = "lightgreen",
    color = "gray"
  ) +
  stat_function(
    fun = dnorm,
    args = list(mean = media_log, sd = sd_log),
    color = "orange",
    linewidth = 1.2
  ) +
  labs(
    title = "Distribución del logaritmo del precio",
    x = "log(Precio)",
    y = "Densidad"
  ) +
  theme_minimal()


# Crear valores observados y ajustados
grafico_modelo <- data.frame(
  Observado = log(casas$Price),
  Ajustado = fitted(modelo_log)
)

#VISUALIZACION DE RECTA ASJUTADA CON VALORES REALES

grafico_modelo <- data.frame(
  Precio_real = casas$Price,
  Precio_predicho = exp(fitted(modelo_log))
)

ggplot(grafico_modelo,
       aes(x = Precio_real, y = Precio_predicho)) +
  geom_point(alpha = .7, size = 0.6) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linewidth = 1
  ) +
  coord_cartesian(xlim = c(0, 500000),
                  ylim = c(0, 500000)) +
  labs(
    title = "Precio real vs. precio predicho (zoom)",
    x = "Precio real (€)",
    y = "Precio predicho (€)"
  ) +
  theme_minimal()

#VISUALIZACION DE RECTA ASJUTADA CON LOG(PRECIO)

ggplot(grafico_modelo,
       aes(x = Precio_real, y = Precio_predicho)) +
  geom_point(alpha = .6, size = 0.1) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linewidth = 1
  ) +
  scale_x_log10() +
  scale_y_log10() +
  labs(
    title = "Precio real vs. precio predicho",
    x = "Precio real (€) [escala log]",
    y = "Precio predicho (€) [escala log]"
  ) +
  theme_minimal()

# Cargar paquete
library(car)

# Modelo completo
modelo_completo <- lm(
  log(Price) ~ LivingArea +
    ElectricCarsCharging +
    NumberOfBedrooms +
    NumberOfBathrooms +
    ConstructionYear +
    Parking +
    Garage +
    Elevator +
    District +
    EnergyCertificate,
  data = casas
)

# Evaluar significancia de cada variable completa
Anova(modelo_completo, type = 2)


modelo_completo <- lm(
  log(Price) ~ LivingArea +
    ElectricCarsCharging +
    NumberOfBedrooms +
    NumberOfBathrooms +
    ConstructionYear +
    Parking +
    Garage +
    Elevator +
    District +
    EnergyCertificate,
  data = casas
)

modelo_sin_energia <- update(
  modelo_completo,
  . ~ . - EnergyCertificate
)

anova(modelo_sin_energia, modelo_completo)


coeficientes <- summary(modelo_completo)$coefficients

tabla_coef <- data.frame(
  Variable = rownames(coeficientes),
  Estimacion = coeficientes[, "Estimate"],
  Error_Estandar = coeficientes[, "Std. Error"],
  t = coeficientes[, "t value"],
  p_value = coeficientes[, "Pr(>|t|)"],
  Efecto_Porcentual = 100 * (exp(coeficientes[, "Estimate"]) - 1)
)

tabla_coef
