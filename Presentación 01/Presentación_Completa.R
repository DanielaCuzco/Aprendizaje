library(fpp3)
library(tidyverse)
library(here)
library(readr)
library(lubridate)
library(zoo)
library(ggplot2)
library(here)


# energia <- read_csv("data/data_energia.csv") %>%
#   mutate(fecha_hora = with_tz(fecha_hora, tzone = "Europe/Madrid")) %>%
#   as_tsibble(index = fecha_hora)
energia <- read_csv(here("data", "data_energia.csv")) |>
  mutate(fecha_hora = with_tz(fecha_hora, tzone = "Europe/Madrid")) |>
  as_tsibble(index = fecha_hora)


#Veamos si la demanda real no tiene huecos

sum(is.na(energia$demanda_real))
#Vemos que sí los tiene, 36 NAs en total -> 0.10%

# 2. Limpieza e imputación
energia_limpia <- energia |>
  mutate(
    valor_semana_pasada = lag(demanda_real, 168),
    valor_interpolado = na.approx(demanda_real, x = fecha_hora, na.rm = FALSE),
    demanda_real = if_else(
      is.na(demanda_real) & !is.na(valor_semana_pasada), 
      valor_semana_pasada,                               
      if_else(is.na(demanda_real),                       
              valor_interpolado,                         
              demanda_real)                              
    )
  ) |>
  select(-valor_semana_pasada, -valor_interpolado)

# Verificación (debe dar 0)
sum(is.na(energia_limpia$demanda_real))

# Análisis Gráfico 
# Serie temporal completa
energia_limpia |>
  autoplot(demanda_real) +
  labs(title = "Demanda eléctrica real en España", y = "Demanda (MW)", x = "Año")

# Gráfico estacional diario
energia_limpia |> 
  gg_season(demanda_real, period = "day") + 
  labs(x = "Hora", title = "Patrón estacional diario") + theme(legend.position = "none")

# Función de Autocorrelación (ACF)
energia_limpia |>
  ACF(demanda_real, lag_max = 168) |>
  autoplot() +
  labs(x = "Retardo (horas)", y = "Autocorrelación", title = "ACF de la Demanda")

#Descomposición y Transformación

# 1. Cálculo del parámetro Box-Cox 
lambda_optimo <- energia_limpia |>
  features(demanda_real, features = guerrero) |>
  pull(lambda_guerrero)

print(paste("El lambda óptimo es:", round(lambda_optimo, 3)))

# 2. Justificación del Logaritmo vs Box-Cox

# Verificamos que el Logaritmo y Box-Cox son casi idénticos
comparacion <- energia_limpia |>
  as_tibble() |>
  mutate(
    log_valor = log(demanda_real),
    boxcox_valor = box_cox(demanda_real, lambda_optimo) 
  )
cor(comparacion$log_valor, comparacion$boxcox_valor, use = "complete.obs")
# (Da 0.997, por lo que usamos logaritmo por ser más fácil de revertir)



# Análisis del Nivel Base Mensual
energia_limpia |>
  index_by(mes = ~ yearmonth(.)) |>
  summarise(demanda_media = mean(demanda_real)) |>
  autoplot(demanda_media) +
  labs(x = "Fecha (Años)", y = "Demanda promedio (MW)", title = "Nivel base de la demanda por mes")

#Me sirve para poder analizar el promedio mensual, vimos que 
#la demanda base sube en invierno y baja en primavera. Como los picos 
#diarios crecen cuando la demanda base es alta, confirmamos que la serie
#es multiplicativa, lo que justifica el uso del logaritmo.


# Descomposición STL
dcmp_stl <- energia_limpia |>
  model(stl = STL(log(demanda_real))) 

components(dcmp_stl) |> autoplot() + labs(title="Descomposición STL", x="Año")
componentes_stl <- components(dcmp_stl) # Tabla de componentes


#  Estadísticas simples
energia_limpia |>
  features(demanda_real, list(mean = mean, sd = sd, min = min, max = max))

energia_limpia |>
  features(demanda_real, quantile)

# Características ACF
energia_limpia |>
  features(demanda_real, feat_acf)

# Características STL (Fuerza de tendencia y estacionalidad)
energia_limpia |>
  features(demanda_real, feat_stl)

# Etapa de especificación -> ver modelos 
# 1. División Train / Test (Sección 5.8)
energia_train <- energia_limpia |> filter_index("2015-01-01" ~ "2017-12-31")
energia_test  <- energia_limpia |> filter_index("2018-01-01" ~ .)

# 2. Especificar y Ajustar los 3 Modelos 
modelos_finales <- energia_train |>
  model(
    Naive = NAIVE(log(demanda_real)),
    SNaive_24 = SNAIVE(log(demanda_real) ~ lag(24)),
    STL_Model = decomposition_model(
      STL(log(demanda_real) ~ trend(window = 25) + season(window = "periodic")),
      NAIVE(season_adjust)
    )
  )

# 3. Diagnóstico de Residuos 
modelos_finales |> select(Naive) |> gg_tsresiduals() + labs(title = "Residuos: Naive", x="Año")
modelos_finales |> select(SNaive_24) |> gg_tsresiduals() + labs(title = "Residuos: SNaive_24", x="Año" )
modelos_finales |> select(STL_Model) |> gg_tsresiduals() + labs(title = "Residuos: STL", x="Año")

# 4. Pronosticar y Evaluar Precisión 
pronosticos <- modelos_finales |> forecast(new_data = energia_test)
tabla_accuracy <- pronosticos |> accuracy(energia_test)
print(tabla_accuracy)



# EVALUACIÓN VISUAL: Pronósticos vs Realidad (Primera semana de 2018)

pronosticos_semana <- pronosticos |> 
  filter(fecha_hora >= as.POSIXct("2018-01-01") & fecha_hora <= as.POSIXct("2018-01-07"))

real_semana <- energia_test |> 
  filter(fecha_hora >= as.POSIXct("2018-01-01") & fecha_hora <= as.POSIXct("2018-01-07"))

grafico_evaluacion <- pronosticos_semana |>
  autoplot(real_semana, level = NULL) +
  labs(
    title = "Pronósticos vs Demanda Real (Semana 1, 2018)", 
    y = "Demanda (MW)", 
    x = "Enero"
  ) +
  theme_minimal()

grafico_evaluacion

# Pronóstico futuro con SNaive_24
# Entrenamos el modelo con TODOS los datos históricos disponibles
modelo_futuro <- energia_limpia |>
  model(SNaive_24 = SNAIVE(log(demanda_real) ~ lag(24)))


# Pronóstico a Corto Plazo (168 horas = 1 semana)

pronostico_semana_futuro <- modelo_futuro |> forecast(h = 168)

grafico_futuro_semana <- pronostico_semana_futuro |>
  autoplot(energia_limpia |> filter_index("2018-12-01" ~ .), level = NULL) +
  labs(
    title = "Pronóstico a Corto Plazo (Próxima semana)",
    y = "Demanda (MW)",
    x = "Semana"
  )

grafico_futuro_semana


# Pronóstico a Mediano Plazo (720 horas = 1 mes)

pronostico_mes_futuro <- modelo_futuro |> forecast(h = 720)

grafico_futuro_mes <- pronostico_mes_futuro |>
  autoplot(energia_limpia |> filter_index("2018-11-01" ~ .)) + # Sin level=NULL para ver las bandas
  labs(
    title = "Pronóstico a Mediano Plazo (Próximo mes)",
    y = "Demanda (MW)",
    x = "Mes"
  ) +
  guides(fill_ramp = guide_legend(title = "Nivel de Confianza"))

grafico_futuro_mes

