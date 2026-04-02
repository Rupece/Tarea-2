### Ejercicios 3, 7 y 8 ###

library(readxl)
library(scales)
library(kableExtra)
library(knitr)
library(tidyverse)
library(tidyr)
library(dplyr) 
library(stringr)
library(ggplot2)
library(kableExtra)
library(mFilter)   
library(vars)
library(xtable)
library(broom)

# Ejercicio 3

# a) 

ruta <- setwd("C:/Users/Rupec/OneDrive/Escritorio/ME/Segundo semestre/Macroeconomia II/2. Consumo/Tarea 2") # directorio de la computadora
# Se usa una función específica para la visualización de los datos
source("C:/Users/Rupec/OneDrive/Escritorio/R/graf_excel.R")

mx <- read_excel("PIB y componentes MX.xlsx", sheet = "PIB")
esp <- read_excel("PIB y componentes ESP.xlsx", sheet = "Sheet1")

# Crear objeto ts multivariado
mex_ts <- ts(
  data = mx[, c("Y", "C", "Cb", "Cs", "I", "G", "XN")],
  start = c(1993, 1),
  frequency = 4
)

mex_ts <- mex_ts/1000

esp_ts <- ts(
  data = esp[, c("Y", "C", "Cb", "Cs", "I", "G", "XN")],
  start = c(1995, 1),
  frequency = 4
)

esp_ts <- esp_ts/1000

# b)

grafica_excel(mex_ts,mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11","#FFD60A"),y_break_by =2000,posicion_leyenda = c(0.15,0.70),date_breaks = "2 years",, grosor_linea = 0.6, titulo = "Gráfica 1:PIB y sus componentes para México",subtitulo = "Miles de millones de pesos constantes de 2018", fuente = "Fuente: elaboración propia con datos de INEGI")
grafica_excel(esp_ts,mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11","#FFD60A"),y_break_by = 50,date_breaks = "2 years", grosor_linea = 0.6, titulo = "Gráfica 2:PIB y sus componentes para España",subtitulo = "Miles de millones de euros constantes de 2020", fuente = "Fuente: elaboración propia con datos del  Instituto Nacional de Estadísticas (INE)")

mex_ts_2 <- mex_ts[,-7]
esp_ts_2 <- esp_ts[,-7]

mex_ts_log <- log(mex_ts_2)
esp_ts_log <- log(esp_ts_2)

grafica_excel(mex_ts_log,mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11"),y_break_by = 0.5,date_breaks = "2 years", grosor_linea = 0.6, titulo = "Gráfica 1:PIB y sus componentes para México",subtitulo = "Logaritmo natural", fuente = "Fuente: elaboración propia con datos de INEGI")
grafica_excel(esp_ts_log,mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11"),y_break_by = 0.5,date_breaks = "2 years", grosor_linea = 0.6, titulo = "Gráfica 2:PIB y sus componentes para España",subtitulo = "Logaritmo natural", fuente = "Fuente: elaboración propia con datos del  Instituto Nacional de Estadísticas (INE)")

# c.1

mex_growth_ts <- ts(
  100 * (mex_ts / stats::lag(mex_ts, -4) - 1),
  start = start(mex_ts),
  frequency = frequency(mex_ts)
)

esp_growth_ts <- ts(
  100 * (esp_ts / stats::lag(esp_ts, -4) - 1),
  start = start(esp_ts),
  frequency = frequency(esp_ts)
)

grafica_excel(mex_growth_ts[,-7],mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11"),y_break_by =10, nombres = c("Y","C","Cb","Cs","I","G"),date_breaks = "2 years", grosor_linea = 0.6, titulo = "Gráfica 5:PIB y sus componentes para México",subtitulo = "Variación anual en porciento", fuente = "Fuente: elaboración propia con datos de INEGI")
grafica_excel(esp_growth_ts[,-7],mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11"),y_break_by =10, nombres = c("Y","C","Cb","Cs","I","G"),date_breaks = "2 years", grosor_linea = 0.6, titulo = "Gráfica 6:PIB y sus componentes para España",subtitulo = "Variación anual en porciento", fuente = "Fuente: elaboración propia con datos del  Instituto Nacional de Estadísticas (INE)")


cov_mex_growth <- cov(na.omit(mex_growth_ts))
xtable(cov_mex_growth,
       caption = "Matriz Var-Cov (Crecimiento) - México",
       digits = 6,
       label = "tab:cov_mex_growth")

cov_esp_growth <- cov(na.omit(esp_growth_ts))

xtable(cov_esp_growth,
       caption = "Matriz Var-Cov (Crecimiento) - España",
       digits = 6,
       label = "tab:cov_spain_growth")

# c.2

mex_hp_ts <- ts(
  apply(mex_ts_log, 2, function(x) hpfilter(x, freq = 1600)$cycle),
  start = start(mex_ts_log),
  frequency = frequency(mex_ts_log)
)

esp_hp_ts <- ts(
  apply(esp_ts_log, 2, function(x) hpfilter(x, freq = 1600)$cycle),
  start = start(esp_ts_log),
  frequency = frequency(esp_ts_log)
)

grafica_excel(mex_hp_ts,mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11"),y_break_by = 0.1, nombres = c("Y","C","Cb","Cs","I","G"),date_breaks = "2 years", grosor_linea = 0.6, titulo = "Gráfica 7:Componentes ciclicos filtro HP del PIB para  México",subtitulo = "Variación anual en porciento", fuente = "Fuente: estimaciones propias con datos de INEGI")
grafica_excel(esp_hp_ts,mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11"),y_break_by = 0.1, nombres = c("Y","C","Cb","Cs","I","G"),date_breaks = "2 years", grosor_linea = 0.6, titulo = "Gráfica 8:Componentes ciclicos filtro HP del PIB para España",subtitulo = "Variación anual en porciento", fuente = "Fuente: estimaciones  propias con datos del  Instituto Nacional de Estadísticas (INE)")

cov_mexico_hp <- cov(mex_hp_ts)
cov_spain_hp  <- cov(esp_hp_ts)

xtable(cov_mexico_hp,
       caption = "Matriz Var-Cov (HP) - México",
       digits = 6,
       label = "tab:cov_mex_hp")

xtable(cov_spain_hp,
       caption = "Matriz Var-Cov (HP) - España",
       digits = 6,
       label = "tab:cov_spain_hp")

# c.3

mexico_bp_ts <- ts(
  apply(mex_ts_log, 2, function(x) bkfilter(x, pl = 6, pu = 32, nfix = 12)$cycle),
  start = start(mex_ts_log),
  frequency = frequency(mex_ts_log)
)

spain_bp_ts <- ts(
  apply(esp_ts_log, 2, function(x) bkfilter(x, pl = 6, pu = 32, nfix = 12)$cycle),
  start = start(esp_ts_log),
  frequency = frequency(esp_ts_log)
)

mexico_bp_ts <- na.omit(mexico_bp_ts)
spain_bp_ts <- na.omit(spain_bp_ts)

grafica_excel(mexico_bp_ts,mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11"),y_break_by = 0.1, nombres = c("Y","C","Cb","Cs","I","G"),date_breaks = "2 years", grosor_linea = 0.6, titulo = "Gráfica 9:Componentes ciclicos filtro BP del PIB para  México",subtitulo = "Variación anual en porciento", fuente = "Fuente: estimaciones propias con datos de INEGI")
grafica_excel(spain_bp_ts,mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11"),y_break_by = 0.1, nombres = c("Y","C","Cb","Cs","I","G"),date_breaks = "2 years", grosor_linea = 0.6, titulo = "Gráfica 10:Componentes ciclicos filtro BP del PIB para España",subtitulo = "Variación anual en porciento", fuente = "Fuente: estimaciones  propias con datos del  Instituto Nacional de Estadísticas (INE)")

cov_mexico_bp <- cov(mexico_bp_ts)
cov_spain_bp  <- cov(spain_bp_ts)

xtable(cov_mexico_bp,
       caption = "Matriz Var-Cov (BP) - México",
       digits = 6,
       label = "tab:cov_mex_bp")

xtable(cov_spain_bp,
       caption = "Matriz Var-Cov (BP) - España",
       digits = 6,
       label = "tab:cov_spain_bp")

# c.4

# México
mexico_log <- na.omit(mex_ts_log)

# Ajustar VAR
var_mex <- VAR(mexico_log, p = 2, type = "const")

# Ciclo BN = residuales + efectos dinámicos de los rezagos
resid_mex <- residuals(var_mex)

# Aproximación del ciclo BN
mexico_bn_ts <- ts(
  resid_mex,  # esto ya está alineado
  start = start(mex_ts_log),
  frequency = frequency(mex_ts_log)
)

# España
spain_log <- na.omit(esp_ts_log)

var_esp <- VAR(spain_log, p = 2, type = "const")

resid_esp <- residuals(var_esp)

spain_bn_ts <- ts(
  resid_esp,
  start = start(esp_ts_log),
  frequency = frequency(esp_ts_log)
)

grafica_excel(mexico_bn_ts,mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11"),y_break_by = 0.1, nombres = c("Y","C","Cb","Cs","I","G"),date_breaks = "2 years", grosor_linea = 0.6, titulo = "Gráfica 9:Componentes ciclicos filtro BN del PIB para  México",subtitulo = "Variación anual en porciento", fuente = "Fuente: estimaciones propias con datos de INEGI")
grafica_excel(spain_bn_ts,mostrar_leyenda = T, colores = c("red","blue","#1D3557","#CBAACB", "#2CA02C","#FF7F11"),y_break_by = 0.1, nombres = c("Y","C","Cb","Cs","I","G"),date_breaks = "2 years", grosor_linea = 0.6, titulo = "Gráfica 10:Componentes ciclicos filtro BN del PIB para España",subtitulo = "Variación anual en porciento", fuente = "Fuente: estimaciones  propias con datos del  Instituto Nacional de Estadísticas (INE)")

cov_mexico_bn <- cov(mexico_bn_ts)
cov_spain_bn  <- cov(spain_bn_ts)

xtable(cov_mexico_bn,
       caption = "Matriz Var-Cov (BN) - México",
       digits = 6,
       label = "tab:cov_mex_bn")

xtable(cov_spain_bn,
       caption = "Matriz Var-Cov (BN) - España",
       digits = 6,
       label = "tab:cov_spain_bn")

# d)

mex_df <- data.frame(
  Year = time(mex_growth_ts),
  Y = mex_growth_ts[, 1],
  C = mex_growth_ts[, 2],
  Cb = mex_growth_ts[, 3],
  Cs = mex_growth_ts[, 4]
)

ggplot(mex_df, aes(x = C, y = Y)) +
  geom_point(color = "steelblue", size = 2) +
  labs(x = "%Δ Consumo agregado", y = "%Δ PIB", 
       title = "México: PIB vs Consumo agregado") +
  theme_minimal()


ggplot(mex_df, aes(x = Cb, y = Y)) +
  geom_point(color = "forestgreen", size = 2) +
  labs(x = "%Δ Consumo bienes", y = "%Δ PIB", 
       title = "México: PIB vs Consumo de bienes") +
  theme_minimal()

ggplot(mex_df, aes(x = Cs, y = Y)) +
  geom_point(color = "darkorange", size = 2) +
  labs(x = "%Δ Consumo servicios", y = "%Δ PIB", 
       title = "México: PIB vs Consumo de servicios") +
  theme_minimal()

# e. 

# Asegurarse que las columnas tengan nombre
colnames(mex_growth_ts[,1:4]) <- c("Producto", "Consumo_agregado", "Bienes", "Servicios")

# Convertir a data frame
growth_df <- as.data.frame(mex_growth_ts[,1:4])

# Calcular varianza y desviación estándar
var_growth <- sapply(growth_df, var, na.rm = TRUE)
sd_growth  <- sapply(growth_df, sd, na.rm = TRUE)

# Crear tabla final
volatility_df <- data.frame(
  Variable = names(growth_df),
  Varianza = round(var_growth, 6),
  Desviacion_Estandar = round(sd_growth, 6)
)

# Generar LaTeX
print(
  xtable(volatility_df, caption = "Volatilidad de las tasas de crecimiento en México"),
  include.rownames = FALSE,
  digits = 6
)

# f)

# Asignar nombres a las series
colnames(mex_growth_ts) <- c("Y", "C", "Cb", "Cs", "I", "G", "XN")
colnames(mex_ts_log)    <- c("Y", "C", "Cb", "Cs", "I", "G")

run_models <- function(var_name) {
  
  C_level    <- mex_ts[, var_name]
  Y_level    <- mex_ts[, "Y"]
  delta_C    <- mex_growth_ts[, var_name]
  delta_Y    <- mex_growth_ts[, "Y"]
  c_log      <- mex_ts_log[, var_name]
  y_log      <- mex_ts_log[, "Y"]
  delta_Y_l1 <- stats::lag(delta_Y, -1)
  
  df1 <- na.omit(data.frame(C = as.numeric(C_level), Y = as.numeric(Y_level)))
  df2 <- na.omit(data.frame(dC = as.numeric(delta_C), dY = as.numeric(delta_Y)))
  df3 <- na.omit(data.frame(dC = as.numeric(delta_C), dY_l1 = as.numeric(delta_Y_l1)))
  df4 <- na.omit(data.frame(c = as.numeric(c_log), y = as.numeric(y_log)))
  
  list(
    m1 = lm(C   ~ Y,     data = df1),
    m2 = lm(dC  ~ dY,    data = df2),
    m3 = lm(dC  ~ dY_l1, data = df3),
    m4 = lm(c   ~ y,     data = df4)
  )
}

fmt_model <- function(modelo, titulo) {
  s  <- summary(modelo)
  cf <- coef(s)
  data.frame(
    Modelo          = titulo,
    `$\\alpha$`     = round(cf[1, 1], 5),
    `T($\\alpha$)`  = round(cf[1, 3], 3),
    `p($\\alpha$)`  = round(cf[1, 4], 4),
    `$\\beta$`      = round(cf[2, 1], 5),
    `T($\\beta$)`   = round(cf[2, 3], 3),
    `p($\\beta$)`   = round(cf[2, 4], 4),
    `$R^2$`         = round(s$r.squared, 4),
    `$\\bar{R}^2$`  = round(s$adj.r.squared, 4),
    check.names = FALSE
  )
}

print_tabla <- function(var_label, modelos) {
  titulos <- c(
    "$C_t = \\alpha + \\beta Y_t$",
    "$\\%\\Delta C_t = \\alpha + \\beta \\%\\Delta Y_t$",
    "$\\%\\Delta C_t = \\alpha + \\beta \\%\\Delta Y_{t-1}$",
    "$c_t = \\alpha + \\beta y_t$"
  )
  tabla <- do.call(rbind, mapply(fmt_model, modelos, titulos, SIMPLIFY = FALSE))
  knitr::kable(tabla,
               caption    = paste0("Resultados de regresión — ", var_label),
               escape     = FALSE,
               align      = c("l","r","r","r","r","r","r","r","r"),
               row.names  = FALSE)
}

# Consumo agregado
modelos_C  <- run_models("C")
print_tabla("Consumo agregado $C$", modelos_C)

# Consumo de bienes
modelos_Cb <- run_models("Cb")
print_tabla("Consumo de bienes $C_b$", modelos_Cb)

# Consumo de servicios
modelos_Cs <- run_models("Cs")
print_tabla("Consumo de servicios $C_s$", modelos_Cs)
## Ejercicio 7

# a)
# Leer cada base
ipc <- read_excel("IPC.xlsx", sheet = "IPC")
nasdaq <- read_excel("NASDAQ.xlsx", sheet = "Annual")
tsx <- read_excel("S&P_TSX.xlsx", sheet = "S&PTSX")

# Unir por 
base_unificada <- ipc %>%
  inner_join(nasdaq, by = "Year") %>%
  inner_join(tsx, by = "Year")

# Convertir a serie de tiempo
base_ts <- ts(
  dplyr::select(base_unificada, IPC, NASDAQ, `S&P_TSX`),
  start = min(base_unificada$Year),
  frequency = 1
)

grafica_excel(base_ts,mostrar_leyenda = T, colores = c("red","blue","#2CA02C"), nombres  = c("IPC","NASDAQ","S&P TSX"),y_break_by = 10000,date_breaks = "4 years", grosor_linea = 0.6, titulo = "Gráfica 1: IPC, NASDAQ Compsite y S&P TSX Composite",subtitulo = "Índice", fuente = "Fuente: elaboración propia con datos de Banco de Mexico, Fed y Bank of Canada")


# b)
# Calcular retornos
retornos_df <- base_unificada %>%
  arrange(Year) %>%
  mutate(
    r_IPC     = ((IPC / lag(IPC)) - 1)*100,
    r_NASDAQ  = ((NASDAQ / lag(NASDAQ)) - 1)*100,
    r_SP_TSX  = ((`S&P_TSX` / lag(`S&P_TSX`)) - 1)*100
  )
# Convertir a ts (quitamos el primer NA)
retornos_ts <- ts(
  retornos_df %>%
    dplyr::select(r_IPC, r_NASDAQ, r_SP_TSX) %>%
    na.omit(),
  start = min(retornos_df$Year) + 1,
  frequency = 1
)

grafica_excel(retornos_ts,mostrar_leyenda = T, colores = c("red","blue","#2CA02C"),nombres = c("IPC","NASDAQ","S&P TSX"), y_break_by = 40,date_breaks = "4 years", grosor_linea = 0.6, titulo = "Gráfica 2: Rendimiento nominal del IPC, NASDAQ Compsite y S&P TSX Composite",subtitulo = "Porciento", fuente = "Fuente: elaboración propia con datos de Banco de Mexico, Fed y Bank of Canada")

# c)

# Leer cada base
cete <- read_excel("CETES.xlsx", sheet = "Sheet2")
tbill_EEUU <- read_excel("TBILL_EEUU.xlsx", sheet = "Annual")
tbill_Canada <- read_excel("TBILL_Canada.xlsx", sheet = "Sheet1")

# Unir por 
base_tasas <- cete %>%
  inner_join(tbill_EEUU, by = "Year") %>%
  inner_join(tbill_Canada, by = "Year")

# Convertir a serie de tiempo
tasas_ts <- ts(
  dplyr::select(base_tasas, CETE, `TBILL_EEUU`, `TBILL_Canada`),
  start = min(base_tasas$Year),
  frequency = 1
)

grafica_excel(tasas_ts,mostrar_leyenda = T, colores = c("red","blue","#2CA02C"),nombres = c("CETE a 364 dias","T BILL a 1 anio EEUU","T BILL a 1 anio Canada"), y_break_by = 1,date_breaks = "4 years", grosor_linea = 0.6, titulo = "Gráfica 3: Tasas de interes a un anio",subtitulo = "Porciento", fuente = "Fuente: elaboración propia con datos de Banco de Mexico, Fed y Bank of Canada")

# d)

# Alinear ventanas de tiempo
common_start <- max(start(retornos_ts), start(tasas_ts))
common_end   <- max(end(retornos_ts), end(tasas_ts))

retornos_alin <- window(retornos_ts, start = common_start, end = common_end)
tasas_alin    <- window(tasas_ts,    start = common_start, end = common_end)

excess_returns_ts <- ts(
  cbind(
    ex_IPC     = retornos_alin[, "r_IPC"]     - tasas_alin[, "CETE"],
    ex_NASDAQ  = retornos_alin[, "r_NASDAQ"]  - tasas_alin[, "TBILL_EEUU"],
    ex_SP_TSX  = retornos_alin[, "r_SP_TSX"]  - tasas_alin[, "TBILL_Canada"]
  ),
  start = common_start,
  frequency = 1
)

grafica_excel(excess_returns_ts,mostrar_leyenda = T, colores = c("red","blue","#2CA02C"),nombres = c("Mexico","EEUU","Canada"), y_break_by = 10,date_breaks = "5 years", grosor_linea = 0.6, titulo = "Gráfica 4: Prima por riesgo",subtitulo = "Porciento", fuente = "Fuente: elaboración propia con datos de Banco de Mexico, Fed y Bank of Canada")

# e)

# México
cons_mx <- read_excel("Consumo_MX.xlsx", sheet = "Consumo")
# USA
cons_usa <- read_excel("Consumo_EEUU.xlsx", sheet = "Annual")
# Canadá
cons_can <- read_excel("Consumo_Can.xlsx", sheet = "Consumption")

cons_mx_ts <- ts(
  dplyr::select(cons_mx, -Year),
  start = min(cons_mx$Year),
  frequency = 1
)

cons_usa_ts <- ts(
  dplyr::select(cons_usa, -Year),
  start = min(cons_usa$Year),
  frequency = 1
)

cons_can_ts <- ts(
  dplyr::select(cons_can, -Year),
  start = min(cons_can$Year),
  frequency = 1
)

common_start <- max(
  start(excess_returns_ts),
  start(cons_mx_ts),
  start(cons_usa_ts),
  start(cons_can_ts)
)

common_end <- max(
  end(excess_returns_ts),
  end(cons_mx_ts),
  end(cons_usa_ts),
  end(cons_can_ts)
)

excess_alin <- window(excess_returns_ts, start = common_start, end = common_end)

g_mx  <- window(cons_mx_ts,  start = common_start, end = common_end)
g_eeuu <- window(cons_usa_ts, start = common_start, end = common_end)
g_can <- window(cons_can_ts, start = common_start, end = common_end)

cov_mx  <- cov(excess_alin[, "ex_IPC"], g_mx)
cov_eeuu <- cov(excess_alin[, "ex_NASDAQ"], g_eeuu)
cov_can <- cov(excess_alin[, "ex_SP_TSX"], g_can)

cov_mx  <- cov_mx/100
cov_eeuu <- cov_eeuu/100
cov_can <- cov_can/100

# f)

## Se hace con el inciso e)

# g) 

## Promedio del excess return

mean_mx  <- mean(excess_alin[, "ex_IPC"])
mean_eeuu <- mean(excess_alin[, "ex_NASDAQ"])
mean_can <- mean(excess_alin[, "ex_SP_TSX"])

# Coeficiente de aversion al riesgo

theta_mx  <- mean_mx  / cov_mx
theta_eeuu <- mean_eeuu / cov_eeuu
theta_can <- mean_can / cov_can

# h)

# Del inciso anterior se saca la covarianza del consumo de bienes importados y el excess return

# i)

# Del inciso g) se estima

## Ejercicio 8

# 1. Parámetros fijos
P  <- 200
N  <- 5
K  <- P - 5 * N          # Precio de ejercicio = 175
r  <- 0.05               # Tasa libre de riesgo
T  <- 1                  # Horizonte total (1 año)
n  <- 2                  # Número de etapas
dt <- T / n              # Duración de cada etapa (0.5 años)

# 2. Volatilidad aleatoria (simulada)
set.seed(NULL)           # semilla distinta en cada ejecución
sigma <- runif(1, 0.10, 0.40)

# 3. Factores u y d de acuerdo con Cox, Ross, and Rubinstein (1979).
#  u = e^(sigma * sqrt(dt))   →  factor de alza
#  d = 1/u                    →  factor de baja 
u <- exp(sigma * sqrt(dt))
d <- 1 / u

# 4. Probabilidad neutral al riesgo
q <- (exp(r * dt) - d) / (u - d)

# 5. Árbol del activo subyacente 
S0  <- P
Su  <- S0 * u
Sd  <- S0 * d
Suu <- Su * u
Sud <- Su * d
Sdd <- Sd * d

# 6. Payoffs del call en t = 2
Cuu <- max(Suu - K, 0)
Cud <- max(Sud - K, 0)
Cdd <- max(Sdd - K, 0)

# 7. Inducción
R   <- exp(r * dt)       # factor de descuento por etapa
Cu  <- (q * Cuu + (1 - q) * Cud) / R
Cd  <- (q * Cud + (1 - q) * Cdd) / R
C0  <- (q * Cu  + (1 - q) * Cd)  / R

## Funcion grafica del arbol

graficar_arbol <- function(etiq_t0, etiq_t1, etiq_t2, titulo,
                           col_nodo0, col_nodo1u, col_nodo1d,
                           col_nodo2uu, col_nodo2ud, col_nodo2dd) {
  
  col_u  <- "#1D9E75"
  col_d  <- "#D85A30"
  
  plot(NA,
       xlim = c(-0.45, 2.6), ylim = c(-2.75, 2.75),
       xlab = "", ylab = "", axes = FALSE,
       main = titulo, cex.main = 1.05, font.main = 2)
  
  for (t in 0:2)
    text(t, -2.55, paste0("t = ", t), col = "gray55", cex = 0.78, font = 2)
  
  segments(0,  0, 1,  1,  col = col_u, lwd = 2)
  segments(0,  0, 1, -1,  col = col_d, lwd = 2)
  segments(1,  1, 2,  2,  col = col_u, lwd = 2)
  segments(1,  1, 2,  0,  col = col_d, lwd = 2)
  segments(1, -1, 2,  0,  col = col_u, lwd = 2)
  segments(1, -1, 2, -2,  col = col_d, lwd = 2)
  
  text(0.47,  0.62, "u", col = col_u, cex = 0.82, font = 2)
  text(0.47, -0.62, "d", col = col_d, cex = 0.82, font = 2)
  text(1.47,  1.62, "u", col = col_u, cex = 0.82, font = 2)
  text(1.47,  0.62, "d", col = col_d, cex = 0.82, font = 2)
  text(1.47, -0.38, "u", col = col_u, cex = 0.82, font = 2)
  text(1.47, -1.62, "d", col = col_d, cex = 0.82, font = 2)
  
  nodo <- function(x, y, l1, l2, bg, borde, c1, c2) {
    w <- 0.37; h <- 0.30
    rect(x-w, y-h, x+w, y+h, col = bg, border = borde, lwd = 1.2)
    text(x, y + 0.10, l1, cex = 0.78, font = 2, col = c1)
    text(x, y - 0.10, l2, cex = 0.70, font = 1, col = c2)
  }
  
  nodo(0,  0, etiq_t0[1], etiq_t0[2], col_nodo0[1],   col_nodo0[2],   col_nodo0[3],   col_nodo0[4])
  nodo(1,  1, etiq_t1[1], etiq_t1[2], col_nodo1u[1],  col_nodo1u[2],  col_nodo1u[3],  col_nodo1u[4])
  nodo(1, -1, etiq_t1[3], etiq_t1[4], col_nodo1d[1],  col_nodo1d[2],  col_nodo1d[3],  col_nodo1d[4])
  nodo(2,  2, etiq_t2[1], etiq_t2[2], col_nodo2uu[1], col_nodo2uu[2], col_nodo2uu[3], col_nodo2uu[4])
  nodo(2,  0, etiq_t2[3], etiq_t2[4], col_nodo2ud[1], col_nodo2ud[2], col_nodo2ud[3], col_nodo2ud[4])
  nodo(2, -2, etiq_t2[5], etiq_t2[6], col_nodo2dd[1], col_nodo2dd[2], col_nodo2dd[3], col_nodo2dd[4])
  
  legend("topleft", bty = "n", cex = 0.76,
         legend = c(sprintf("sigma = %.2f%%", sigma*100),
                    sprintf("u = %.4f", u),
                    sprintf("d = %.4f", d),
                    sprintf("q = %.4f", q)),
         col = c("gray40", col_u, col_d, "gray40"),
         lty = c(NA, 1, 1, NA), lwd = 2, pch = NA)
}

## Grafica arboles 

par(mfrow = c(1, 2), mar = c(2, 1, 3, 1), bg = "white")

# Activo subyacente
graficar_arbol(
  etiq_t0   = c(sprintf("S0 = $%.2f", S0),  "Hoy"),
  etiq_t1   = c(sprintf("Su = $%.2f", Su),  sprintf("+%.1f%%", (u-1)*100),
                sprintf("Sd = $%.2f", Sd),  sprintf("%.1f%%",  (d-1)*100)),
  etiq_t2   = c(sprintf("Suu=$%.2f", Suu), sprintf("+%.1f%%", (u^2-1)*100),
                sprintf("Sud=$%.2f", Sud), sprintf("+%.1f%%", (u*d-1)*100),
                sprintf("Sdd=$%.2f", Sdd), sprintf("%.1f%%",  (d^2-1)*100)),
  titulo      = sprintf("Activo  P = $%g | sigma = %.1f%%", P, sigma*100),
  col_nodo0   = c("#E6F1FB","#378ADD","#042C53","#185FA5"),
  col_nodo1u  = c("#E1F5EE","#1D9E75","#04342C","#0F6E56"),
  col_nodo1d  = c("#FAECE7","#D85A30","#4A1B0C","#993C1D"),
  col_nodo2uu = c("#E1F5EE","#1D9E75","#04342C","#0F6E56"),
  col_nodo2ud = c("#F1EFE8","#888780","#2C2C2A","#5F5E5A"),
  col_nodo2dd = c("#FAECE7","#D85A30","#4A1B0C","#993C1D")
)

# Call europea
graficar_arbol(
  etiq_t0   = c(sprintf("C0 = $%.2f", C0),  "Precio call"),
  etiq_t1   = c(sprintf("Cu = $%.2f", Cu),  "No ejercicio",
                sprintf("Cd = $%.2f", Cd),  "No ejercicio"),
  etiq_t2   = c(sprintf("Cuu=$%.2f", Cuu), sprintf("max(%.0f-K)", Suu),
                sprintf("Cud=$%.2f", Cud), sprintf("max(%.0f-K)", Sud),
                sprintf("Cdd=$%.2f", Cdd), sprintf("max(%.0f-K)", Sdd)),
  titulo      = sprintf("Long-Call europea  K = $%g | r = %.0f%%", K, r*100),
  col_nodo0   = c("#E1F5EE","#1D9E75","#04342C","#0F6E56"),
  col_nodo1u  = c("#E1F5EE","#1D9E75","#04342C","#0F6E56"),
  col_nodo1d  = c("#FAEEDA","#EF9F27","#412402","#854F0B"),
  col_nodo2uu = c("#E1F5EE","#1D9E75","#04342C","#0F6E56"),
  col_nodo2ud = c(ifelse(Cud > 0,"#FAEEDA","#FCEBEB"),
                  ifelse(Cud > 0,"#EF9F27","#E24B4A"),
                  ifelse(Cud > 0,"#412402","#501313"),
                  ifelse(Cud > 0,"#854F0B","#A32D2D")),
  col_nodo2dd = c("#FCEBEB","#E24B4A","#501313","#A32D2D")
)

par(mfrow = c(1, 1))

