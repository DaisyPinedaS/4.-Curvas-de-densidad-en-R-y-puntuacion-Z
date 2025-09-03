#Un grupo de investigadores realizó un muestreo en distintas zonas costeras para 
#evaluar la concentración de oxígeno disuelto (mg/L) en el agua de un estuario a lo largo de un día.


# Creamos un vector con datos simulados
# ------------------------------
# 1. Datos
# ------------------------------
oxigeno <- c(7.2, 8.1, 6.9, 7.5, 8.3, 7.8, 6.5, 8.0, 
             7.1, 7.6, 8.4, 6.8, 7.9, 8.2, 7.3, 6.7, 
             2.1,   # outlier bajo (descarga contaminante)
             15.0,  # outlier alto (oleaje/fotosíntesis intensa)
             7.4, 7.0, 8.5, 6.6, 7.7, 8.1, 7.9, 6.9, 
             7.8, 7.2, 8.3, 6.8) 
df <- data.frame(oxigeno)

# ------------------------------
# 2. Estadísticas descriptivas
# ------------------------------
# Resumen general
summary(oxigeno)

# Desviación estándar y varianza
sd_val <- sd(oxigeno)
var_val <- var(oxigeno)
sd_val
var_val

# Coeficiente de variación (%)
CV <- sd_val / mean(oxigeno) * 100
CV

# Función para calcular error estándar de la media (SEM)
sem <- function(x) sd(x) / sqrt(length(x))
SEM <- sem(oxigeno)
SEM

# ------------------------------
# 3. Percentiles y cuartiles
# ------------------------------
# Percentiles deseados
percentiles <- quantile(oxigeno, probs = c(0.25, 0.5, 0.75, 0.9))
percentiles

# Percentiles 0% a 100% cada 10%
percentiles_10 <- quantile(oxigeno, probs = seq(0, 1, 0.1))
percentiles_10

# probs indica los percentiles que quieres calcular (valores entre 0 y 1).
#Por ejemplo:
#  0.25 → percentil 25 (primer cuartil)
#  0.5 → percentil 50 (mediana)
#  0.75 → percentil 75 (tercer cuartil)

####En R, los cuartiles son simplemente percentiles específicos:
#  Q1 = percentil 25 → primer cuartil
#  Q2 = percentil 50 → segundo cuartil = mediana
#  Q3 = percentil 75 → tercer cuartil


# ------------------------------
# 4. Puntuaciones Z
# ------------------------------
media <- mean(oxigeno)
desv <- sd(oxigeno)
z_scores <- (oxigeno - media) / desv
z_scores

#Interpretación:

#Z=0 → el valor coincide con la media
#Z>0 → el valor está por encima de la media
#Z<0 → el valor está por debajo de la media

#Cada valor del vector datos se transforma en su puntuación Z correspondiente.
#Puedes usar estas puntuaciones para detectar valores atípicos (usualmente Z > 2 o Z < -2) o para normalizar datos.

# ------------------------------
# 5. Gráficos
# ------------------------------
library(ggplot2)
# 5.1 Boxplot básico
ggplot(df, aes(y = oxigeno)) +
  geom_boxplot(fill = "lightblue", color = "darkblue") +
  labs(title = "Boxplot de Percentiles", y = "Valor") +
  theme_minimal(base_size = 14)

# 5.2 Boxplot con outliers destacados
ggplot(df, aes(y = oxigeno)) +
  geom_boxplot(fill = "lightblue", color = "darkblue",
               outlier.colour = "red", outlier.shape = 19) +
  labs(title = "Diagrama de caja y bigotes", y = "oxígeno disuelto (mg/L)") +
  theme_minimal(base_size = 14)

# 5.3 Gráfico de percentiles (línea)
df_perc <- data.frame(Percentil = names(percentiles_10),
                      Valor = as.numeric(percentiles_10))
ggplot(df_perc, aes(x = Percentil, y = Valor, group = 1)) +
  geom_line(color = "darkred") +
  geom_point(color = "blue", size = 3) +
  labs(title = "Gráfico de Percentiles", x = "Percentiles", y = "oxígeno disuelto (mg/L)") +
  theme_minimal(base_size = 14)

# 5.4 Gráfico de campana con percentiles
df_percentiles <- data.frame(
  x = as.numeric(percentiles[1:3]),  # Q1, mediana, Q3
  label = names(percentiles[1:3])
)
ggplot(df, aes(x = oxigeno)) +
  geom_density(fill = "lightblue", alpha = 0.5) +
  geom_vline(data = df_percentiles, aes(xintercept = x), 
             color = "red", linetype = "dashed", size = 1) +
  geom_text(data = df_percentiles, aes(x = x, y = 0, label = label), 
            color = "red", vjust = -0.5, angle = 90) +
  labs(title = "Gráfico de campana con percentiles", x = "oxígeno disuelto (mg/L)", y = "Densidad de probabilidad estimada") +
  theme_minimal(base_size = 14)
#El eje Y no representa la cantidad de mediciones directamente, 
#sino qué tan probable es encontrar observaciones en cada rango de oxígeno.



