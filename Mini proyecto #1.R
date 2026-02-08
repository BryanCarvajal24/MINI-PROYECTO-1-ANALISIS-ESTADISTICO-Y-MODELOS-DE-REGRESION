install.packages("gridExtra")
install.packages("readxl")
install.packages("dplyr")
install.packages("stargazer")
install.packages("ggplot2")
install.packages("AER")
install.packages("pscl")
install.packages("tidyr")
install.packages("writexl")
install.packages("mice")
install.packages("MASS")
install.packages("naniar")


library(data.table)
library(ggplot2)
library(gridExtra)
library(dplyr)
library(readxl)
library(dplyr)
library(stargazer)
library(AER)
library(pscl)
library(tidyr)
library(writexl)
library(mice)
library(AER)
library(MASS)
library(naniar)


#Nombres:
  #Bryan Burbano Carvajal
  #Jhon David Franco


#Usar el directorio de trabajo donde están los datasets, ejemplo

#setwd("G:/Mi unidad/UAO/SEMESTRES INGENIERÍA DE DATOS E I.A/SEMESTRE 5/ESTADISTICA Y PROBABILIDAD II/MINI PROYECTO 1")
#getwd()








#CASO 1---------------------------------------------------------------


# A.) (EDA) Dataset Inicial------------------



Datos_1 <- read_excel("Datos_1.xlsx")
head(Datos_1)
dim(Datos_1)
names(Datos_1)
str(Datos_1)




# A.1 Tablas


#Proporcion = Frec.Presente / (Frec.Presente + Frec.Ausente)
#No necesitamos la cantidad de niños con malformaciones, sino la parte (proporcion) del total de niños que presentó malformaciones para cada nivel de alcohol


Datos_1$Total <- Datos_1$`Frec.Presente` + Datos_1$`Frec.Ausente`
Datos_1$Proporción <- Datos_1$`Frec.Presente` / Datos_1$Total
head(Datos_1)



Datos_1$PorcentajeProporción <- round(Datos_1$Proporción * 100, 3)
head(Datos_1)






# A.2 Indicadores


print(media_pond_p   <- weighted.mean(Datos_1$Proporción, Datos_1$Total))
print(mediana_p <- median(rep(Datos_1$Proporción, Datos_1$Total)))
print(min_p     <- min(Datos_1$Proporción))
print(max_p     <- max(Datos_1$Proporción))
print(sd_p      <- sd(rep(Datos_1$Proporción, Datos_1$Total)))
print(rango_p   <- max_p - min_p)




# A.3 Gráficos


g1 <- ggplot(Datos_1, aes(x = Alcohol, y = PorcentajeProporción)) +
  geom_point(size = 3, color = "blue") +
  geom_line(group = 1, color = "blue") +
  labs(
    title = "Proporción de niños con malformaciones vs nivel de consumo de alcohol de la madre",
    x = "Nivel de consumo de alcohol de la madre",
    y = "Proporción de niños con malformaciones (%)"
  ) +
  scale_x_continuous(
    breaks = Datos_1$Alcohol  # x
  ) +
  scale_y_continuous(
    limits = c(0, 3.0)  # y
  ) +
  theme_minimal()

print(g1)







# A.) (EDA) Dataset Final------------------



# Expandimos el dataset

Datos_1_expandido <- Datos_1 %>%
  rowwise() %>%
  do(data.frame(
    Alcohol = rep(.$Alcohol, .$Frec.Presente + .$Frec.Ausente),
    Malformacion = c(rep(1, .$Frec.Presente), rep(0, .$Frec.Ausente))
  ))
head(Datos_1_expandido)
dim(Datos_1_expandido)
names(Datos_1_expandido)

write_xlsx(Datos_1_expandido, path = "Datos_1_expandido.xlsx")




# A.1 Indicadores



print(media_m <- mean(Datos_1_expandido$Malformacion))
print(mediana_m <- median(Datos_1_expandido$Malformacion))
print(min_m <- min(Datos_1_expandido$Malformacion))
print(max_m <- max(Datos_1_expandido$Malformacion))
print(sd_m <- sd(Datos_1_expandido$Malformacion))
print(rango_m <- max_m - min_m)







# B.) Modelos de Regresión Propuestos



### MODELO 1: REGRESiÓN LOGISTICA


mod_logistico <- glm(Malformacion ~ Alcohol,
                     family = binomial(link = "logit"),
                     data = Datos_1_expandido)

summary(mod_logistico)




g2 <- ggplot(Datos_1_expandido, aes(x = Alcohol, y = Malformacion)) +
  geom_point() +
  stat_smooth(method = "glm",
              method.args = list(family = binomial(link = "logit")),
              se = FALSE,
              color = "darkblue")

print(g2)





### MODELO 2: REGRESIÓN PROBIT


mod_probit <- glm(Malformacion ~ Alcohol,
                  family = binomial(link = "probit"),
                  data = Datos_1_expandido)

summary(mod_probit)



g3 <- ggplot(Datos_1_expandido, aes(x = Alcohol, y = Malformacion)) +
  geom_point() +
  stat_smooth(method = "glm",
              method.args = list(family = binomial(link = "probit")),
              se = FALSE,
              color = "red")

print(g3)





## B.1) Comparación de modelos




# AIC y BIC para modelo logístico y probit

print("AIC")
mod_logistico$aic
mod_probit$aic

print("BIC")
BIC(mod_logistico)
BIC(mod_probit)



# Pseudo R² para modelo logístico y probit


pseudo_r2_logit <- (mod_logistico$null.deviance - mod_logistico$deviance) / mod_logistico$null.deviance*100
pseudo_r2_probit <- (mod_probit$null.deviance - mod_probit$deviance) / mod_probit$null.deviance*100


print(pseudo_r2_logit)
print(pseudo_r2_probit)



# Devianza residual Modelo logístico
desv_logit <- list(
  dev.residual = deviance(mod_logistico),
  gl = df.residual(mod_logistico),
  valor.p = pchisq(deviance(mod_logistico), df.residual(mod_logistico), lower.tail = FALSE)
)

# Devianza residual Modelo probit
desv_probit <- list(
  dev.residual = deviance(mod_probit),
  gl = df.residual(mod_probit),
  valor.p = pchisq(deviance(mod_probit), df.residual(mod_probit), lower.tail = FALSE)
)

print(desv_logit)
print(desv_probit)





g4 <- plot(Datos_1_expandido$Alcohol, Datos_1_expandido$Malformacion,
           xlab = "Nivel de alcohol",
           ylab = "Malformación",
           xlim = c(0, 40))

curve(predict(mod_logistico, data.frame(Alcohol = x), type = "resp"),
      add = TRUE, col = "darkblue", lwd = 2)

curve(predict(mod_probit, data.frame(Alcohol = x), type = "resp"),
      add = TRUE, col = "red", lwd = 2)

legend("right",
       legend = c("Logística", "Probit"),
       col = c("darkblue", "red"),
       lwd = 2, lty = 1)

print(g4)










#CASO 2---------------------------------------------------------------


## A.) (EDA) Dataset Inicial------------------



Datos_2 <- read_excel("Datos_2.xlsx")
head(Datos_2)
dim(Datos_2)
names(Datos_2)
str(Datos_2)


# A.2 Gráficos



# Gráfico de valores Nulos por columna

Datos_2 %>%
  { data.frame(variable = names(.), n_na = colSums(is.na(.))) } %>%
  ggplot(aes(x = variable, y = n_na)) +
  geom_col(fill = "darkblue") +
  geom_text(aes(label = n_na), vjust = -0.5, color = "black") +
  labs(title = "Cantidad de valores NA por columna",
       x = "Variables",
       y = "Cantidad de Nulos") +
  theme_minimal()



# Porcentaje de valores nulos por columna

porcentaje_nulos <- sapply(Datos_2, function(x) mean(is.na(x)) * 100)

print(porcentaje_nulos)





# Histograma del puntaje de matemáticas sin nulos (DATA INCIAL)

g6 <- ggplot(Datos_2, aes(x = puntaje_mat)) +
  geom_histogram(binwidth = 2, fill = "darkorange", color = "black", na.rm = TRUE) +   #na.rm = TRUE , para ignorar los nulos
  labs(title = "Distribución del puntaje de matemáticas (datos originales sin nulos)",
       x = "Puntaje en matemáticas",
       y = "Frecuencia") +
  theme_minimal()

print(g6)





# Boxplot del puntaje de matemáticas sin nulos   (DATA INCIAL)

g7 <- ggplot(Datos_2, aes(y = puntaje_mat)) +
  geom_boxplot(fill = "seagreen", color = "black", na.rm = TRUE) +
  labs(title = "Boxplot del puntaje de matemáticas (datos originales sin nulos)",
       y = "Puntaje en matemáticas") +
  theme_minimal()

print(g7)



# cómo se comportan los nulos de puntaje_mat según programa y num_premios

# Ver distribución de nulos por programa
table(Datos_2$programa, is.na(Datos_2$puntaje_mat))

# Ver promedio de premios en casos con y sin nulos
aggregate(num_premios ~ is.na(puntaje_mat), data = Datos_2, mean)

# También el conteo total de nulos
sum(is.na(Datos_2$puntaje_mat))





#Usamos imputación múltiple, porqueconsidera la relación entre variables, mantiene la variabilidad de los datos y genera estimaciones más realistas


set.seed(123)
imputacion <- mice(Datos_2, m = 5, method = "pmm", seed = 123)

Datos_2 <- complete(imputacion, 1)


head(Datos_2)
dim(Datos_2)
str(Datos_2)
colSums(is.na(Datos_2))



# Muestra aleatoria del 70% de los datos

set.seed(123)


tamano_muestra <- floor(0.7 * nrow(Datos_2))


Datos_2_muestra <- Datos_2 %>%
  sample_n(size = tamano_muestra)

head(Datos_2_muestra)
dim(Datos_2_muestra)
str(Datos_2_muestra)

write_xlsx(Datos_2_muestra, "Datos_2_muestra.xlsx")








## A.) (EDA) Dataset FINAL------------------


# A.1 Indicadores



# num_premios (respuesta, numérica discreta)
print(media_premios   <- mean(Datos_2_muestra$num_premios))
print(mediana_premios <- median(Datos_2_muestra$num_premios))
print(sd_premios      <- sd(Datos_2_muestra$num_premios))
print(min_premios     <- min(Datos_2_muestra$num_premios))
print(max_premios     <- max(Datos_2_muestra$num_premios))




# puntaje_mat (predictora, numérica continua)
print(media_puntaje   <- mean(Datos_2_muestra$puntaje_mat))
print(mediana_puntaje <- median(Datos_2_muestra$puntaje_mat))
print(sd_puntaje      <- sd(Datos_2_muestra$puntaje_mat))
print(min_puntaje     <- min(Datos_2_muestra$puntaje_mat))
print(max_puntaje     <- max(Datos_2_muestra$puntaje_mat))





# A.2 Gráficos



g9 <- ggplot(Datos_2_muestra, aes(x = programa, fill = programa)) +
  geom_bar(color = "black") +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.5, color = "black", size = 4) +
  labs(title = "Distribución de los estudiantes por programa",
       x = "Programa",
       y = "Frecuencia") +
  scale_fill_manual(values = c("darkorange", "seagreen3", "dodgerblue3")) +
  theme_minimal()

print(g9)






g10 <- ggplot(Datos_2_muestra, aes(x = puntaje_mat)) +
  geom_histogram(binwidth = 2, fill = "darkorange", color = "black") +
  labs(title = "Distribución del puntaje de matemáticas", x = "Puntaje", y = "Frecuencia") +
  theme_minimal()

print(g10)





g11 <- ggplot(Datos_2_muestra, aes(x = num_premios)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
  labs(title = "Distribución del Número de Premios", x = "Número de Premios", y = "Frecuencia") +
  theme_minimal()

print(g11)



#Problema de sobredisperción

var(Datos_2_muestra$num_premios)
mean(Datos_2_muestra$num_premios)




g12 <- ggplot(Datos_2_muestra, aes(x = programa, y = puntaje_mat, fill = programa)) +
  geom_boxplot(color = "black") +
  labs(title = "Distribución del Puntaje de Matemáticas por Programa",
       x = "Programa",
       y = "Puntaje") +
  scale_fill_manual(values = c("darkorange", "seagreen3", "dodgerblue3")) +
  theme_minimal()

print(g12)




#Codificamos la varible programa, y ponemos esa varible como factor para que se tome como factor y no como numerico

Datos_2_muestra$programa <- factor(Datos_2_muestra$programa,
                                   levels = c("General", "Academico", "Vocacional"))


head(Datos_2_muestra)






## B.) Modelos de Regresión Propuestos


### MODELO 1: REGRESiÓN POISSON




mod.pois <- glm(num_premios ~ puntaje_mat + programa ,
                family = poisson(link = "log"),
                data = Datos_2_muestra)

summary(mod.pois)





grid_pois <- expand.grid(
  puntaje_mat = seq(min(Datos_2_muestra$puntaje_mat),
                    max(Datos_2_muestra$puntaje_mat),
                    length.out = 100),
  programa = levels(Datos_2_muestra$programa)
)
grid_pois$pred <- predict(mod.pois, newdata = grid_pois, type="response")
grid_pois$modelo <- "Poisson"






g13 <- ggplot(Datos_2_muestra, aes(puntaje_mat, num_premios, color=programa)) +
  geom_point(alpha=0.5) +
  geom_line(data=grid_pois, aes(y=pred), size=1) +
  labs(title="Modelo Poisson")
print(g13)






### MODELO 2: REGRESiÓN BINOMIAL NEGATIVO




mod.nb <- glm.nb(num_premios ~ puntaje_mat + programa,
                 data = Datos_2_muestra)


summary(mod.nb)




grid_nb <- expand.grid(
  puntaje_mat = seq(min(Datos_2_muestra$puntaje_mat),
                    max(Datos_2_muestra$puntaje_mat),
                    length.out = 100),
  programa = levels(Datos_2_muestra$programa)
)
grid_nb$pred <- predict(mod.nb, newdata = grid_nb, type="response")
grid_nb$modelo <- "Binomial Negativa"




g14 <- ggplot(Datos_2_muestra, aes(puntaje_mat, num_premios, color=programa)) +
  geom_point(alpha=0.5) +
  geom_line(data=grid_nb, aes(y=pred), size=1) +
  labs(title="Modelo Binomial Negativa")
print(g14)






## B.1) Comparación de modelos



# AIC y BIC para modelo logístico y probit


# AIC
print("AIC")
mod.pois$aic
mod.nb$aic

# BIC
print("BIC")
BIC(mod.pois)
BIC(mod.nb)




# Pseudo R² para modelos Poisson y Binomial Negativo
pseudo_r2_pois <- (mod.pois$null.deviance - mod.pois$deviance) / mod.pois$null.deviance * 100
pseudo_r2_nb   <- (mod.nb$null.deviance   - mod.nb$deviance)   / mod.nb$null.deviance   * 100

print(pseudo_r2_pois)
print(pseudo_r2_nb)




# Devianza residual Modelo Poisson
desv_pois <- list(
  dev.residual = deviance(mod.pois),
  gl = df.residual(mod.pois),
  valor.p = pchisq(deviance(mod.pois), df.residual(mod.pois), lower.tail = FALSE)
)

# Devianza residual Modelo Binomial Negativo
desv_nb <- list(
  dev.residual = deviance(mod.nb),
  gl = df.residual(mod.nb),
  valor.p = pchisq(deviance(mod.nb), df.residual(mod.nb), lower.tail = FALSE)
)

print(desv_pois)
print(desv_nb)








grid_all <- rbind(grid_pois, grid_nb)

g15 <- ggplot(Datos_2_muestra, aes(puntaje_mat, num_premios, color=programa)) +
  geom_point(alpha=0.4) +
  geom_line(data=grid_all, aes(y=pred, linetype=modelo), size=1) +
  labs(title="Comparación Poisson vs Binomial Negativa")
print(g15)










#CASO 3---------------------------------------------------------------




data <- read_excel("Datos_MP1.xlsx", sheet = "Datos_3")
dim(data)
str(data)



## A.) (EDA) Dataset INICIAL------------------




#########
# Nulos
#########
#Nulos en el conjunto
round(mean(is.na(data)) * 100, 2)
sum(is.na(data))

# Nulos por columna
data.frame(
  Columna = names(data),
  Nulos = colSums(is.na(data)),
  Porcentaje = round(colMeans(is.na(data)) * 100, 2)
)






######################
# Gráficas EDA Inicial
######################



# Total de inversión social por equipo
ggplot(data, aes(x = reorder(Equipo, inv_social_millones), y = inv_social_millones)) +
  geom_col(fill = "lightsteelblue")+ 
  coord_flip() +
  labs(
    x= "Equipo",
    y="Inversión total"
  ) +
  theme_minimal()+
  theme(
    plot.title = element_text(size = 12, face = "bold", vjust = 0.5),
    axis.title = element_text(size = 10),
    axis.text.y = element_text(size = 8.5)
  )




# Total de arrestos por equipo
ggplot(data, aes(x = reorder(Equipo, num_arrestos), 
                 y = num_arrestos)) +
  geom_col(fill = "salmon")+
  coord_flip() +
  labs(
    x = "Equipo",
    y = "Número de arrestos"
  ) +
  theme_minimal()+
  theme(
    plot.title = element_text(size =12, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 10),
    axis.text.y = element_text(size = 8.5)
  )






ggplot(data, aes(x=asistencia_miles, y=inv_social_millones))+ 
  geom_point(shape = 20, size = 3.5, color =  "mediumpurple1") +
  theme_minimal()+
  labs(
    x = "Asistencia (miles)",
    y = "Inversión social (millones)"
  )+
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust= 0.5),
    axis.title = element_text(size = 10)
  )





# Asistencia vs número de arrestos
ggplot(data, aes(x= asistencia_miles, y=num_arrestos )) +
  geom_point(shape = 20, size = 3.5, color = "steelblue")+
  theme_minimal()+
  labs(
    x = "Asistencia (miles)",
    y = "Número de arrestos",
    
  )+
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 10),
  )




# Asistencia vs número de arrestos

ggplot(data, aes(x = num_arrestos, y = inv_social_millones))+
  geom_point(shape = 20, size = 3.5, color = "indianred")+
  theme_minimal()+
  labs (
    x = "Número de arrestos",
    y = "Inversión social (millones)"
  )
theme(
  plot.axis = element_text(size = 10)
)






# Histograma de arrestos
ggplot(data, aes(x = num_arrestos)) +
  geom_histogram(binwidth = 20, fill = "salmon", color = "black", ) +
  theme_minimal()+
  labs(
    x = "Número de arrestos",
    y = "Frecuencia de arrestos",
  )+
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 10)
  )





###############################
# Datos Faltantes / Tratamiento
###############################


# Gráfica de datos perdidos vs 
ggplot(data, mapping = aes(x = num_arrestos, y = asistencia_miles)) + 
  geom_miss_point() +
  labs(
    x = "Número de arrestos",
    y = "Asistencia (miles)",
  )+
  theme_minimal()




ggplot(data, mapping = aes(x = num_arrestos, y = inv_social_millones))+
  geom_miss_point()+
  labs(
    x = "Número de arrestos",
    y = "Inversión social (millones)",
  )+
  theme_minimal()





# Imputación múltiple


imp <- mice(data[, -1], seed = 2001, m = 10, print = FALSE)

summary(imp)

stripplot(imp, pch = 20, cex = 1.2)





# Tomar la imputación 5 completa

data_imp5 <- complete(imp, 5)

# Agregar nuevamente la variable Equipo

data_imp5$Equipo <- data$Equipo





###################
# Muestra Aleatoria
###################

# Fijamos una semilla para la muestra
set.seed(2001)

# Muesta aleatoria del 70% de los datos del conjunto
sample_imp5 <- data_imp5 %>%
  slice_sample(prop = 0.7)


dim(sample_imp5)
str(sample_imp5)

# Exportar sample al directorio actual

write_xlsx(sample_imp5, path = "./Datos_3_sample.xlsx")






## A.) (EDA) Dataset FINAL------------------


########
# EDA 2
########


head(sample_imp5, n = 1)
str(sample_imp5)


# Cantidad de nulos en la muestra imputada
sum(is.na(sample_imp5))




# Total de inversión social por equipo
ggplot(sample_imp5, aes(x = reorder(Equipo, inv_social_millones), y = inv_social_millones)) +
  geom_col(fill = "lightsteelblue")+ 
  coord_flip() +
  labs(
    x= "Equipo",
    y="Inversión total"
  ) +
  theme_minimal()+
  theme(
    plot.title = element_text(size = 12, face = "bold", vjust = 0.5),
    axis.title = element_text(size = 10),
    axis.text.y = element_text(size = 8.5)
  )





# Muestra del Total de arrestos por equipo
ggplot(sample_imp5, aes(x = reorder(Equipo, num_arrestos), 
                        y = num_arrestos)) +
  geom_col(fill = "salmon")+
  coord_flip() +
  labs(
    x = "Equipo",
    y = "Número de arrestos"
  ) +
  theme_minimal()+
  theme(
    plot.title = element_text(size =12, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 10),
    axis.text.y = element_text(size = 8.5)
  )




ggplot(sample_imp5, aes(x=asistencia_miles, y=inv_social_millones))+ 
  geom_point(shape = 20, size = 3.5, color =  "mediumpurple1") +
  theme_minimal()+
  labs(
    x = "Asistencia (miles)",
    y = "Inversión social (millones)"
  )+
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust= 0.5),
    axis.title = element_text(size = 10)
  )




# Asistencia vs número de arrestos
ggplot(sample_imp5, aes(x= asistencia_miles, y=num_arrestos )) +
  geom_point(shape = 20, size = 3.5, color = "steelblue")+
  theme_minimal()+
  labs(
    x = "Asistencia (miles)",
    y = "Número de arrestos",
    
  )+
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 10),
  )





# Arrestos vs Inversión social

ggplot(sample_imp5, aes(x = num_arrestos, y = inv_social_millones))+
  geom_point(shape = 20, size = 3.5, color = "indianred")+
  theme_minimal()+
  labs (
    x = "Número de arrestos",
    y = "Inversión social (millones)"
  )
theme(
  plot.axis = element_text(size = 10)
)




# Histograma de arrestos
ggplot(sample_imp5, aes(x = num_arrestos)) +
  geom_histogram(binwidth = 20, fill = "salmon", color = "black", ) +
  theme_minimal()+
  labs(
    x = "Número de arrestos",
    y = "Frecuencia de arrestos",
  )+
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 10)
  )




# B.) Modelos de Regresión Propuestos




# Modelo de Tasas en una imputación específica
tasa_model = glm(num_arrestos ~ inv_social_millones + offset(log(asistencia_miles)),
                 family = poisson(link = "log") ,data = sample_imp5)

# Modelo de tasas considerando sobre dispersión
tasa_disp_model = glm.nb(num_arrestos ~ inv_social_millones + offset(log(asistencia_miles)), 
                         data = sample_imp5)

# Modelo de conteos Poisson
poisson_model = glm(num_arrestos ~ asistencia_miles + inv_social_millones, family = poisson(link = "log"), data = sample_imp5)

# Modelo Binomial Negativa
bn_model <- glm.nb(num_arrestos ~ asistencia_miles + inv_social_millones, data = sample_imp5)





summary(tasa_model)
summary(tasa_disp_model)
summary(poisson_model)
summary(bn_model)



#######################################################
# Verificar sobredispersión en la variable de respuesta
######################################################
var(sample_imp5$num_arrestos)
mean(sample_imp5$num_arrestos)



# Comparar AIC y BIC entre modelos
AIC(tasa_model,tasa_disp_model, poisson_model, bn_model)
BIC(tasa_model, tasa_disp_model, poisson_model, bn_model)






# Comparación devianza residual vs grados de libertad en modelo de tasas con Poisson
list(
  dev_residual = deviance(tasa_model),
  gl = df.residual(tasa_model),
  valor_p = pchisq(deviance(tasa_model), 
                   df.residual(tasa_model), 
                   lower.tail = FALSE)
)

# Comparación devianza residual vs grados de libertad en modelo de tasas con Binomial Negativa
list(
  dev_residual = deviance(tasa_disp_model),
  gl = df.residual(tasa_disp_model),
  valor_p = pchisq(deviance(tasa_disp_model), 
                   df.residual(tasa_disp_model), 
                   lower.tail = FALSE)
)






####################################
# Gráficas comparativas de modelos
####################################

# Gráfica comparativa de modelos propuestos
plot(data$inv_social_millones, data$num_arrestos,
     xlab = "Inversión social (millones)",
     ylab = "Asistencia (miles)",
     pch = 20, col = "black")

curve(predict(tasa_model, data.frame(inv_social_millones=x, asistencia_miles=mean(sample_imp5$asistencia_miles)), type="resp"), add=TRUE, col=3, lwd=1)
curve(predict(tasa_disp_model, data.frame(inv_social_millones=x, asistencia_miles=mean(sample_imp5$asistencia_miles)), type="resp"), add=TRUE, col=2, lwd=1)
curve(predict(poisson_model, data.frame(inv_social_millones=x, asistencia_miles=mean(sample_imp5$asistencia_miles)), type="resp"), add=TRUE, col=5, lwd=1)
curve(predict(bn_model, data.frame(inv_social_millones=x, asistencia_miles=mean(sample_imp5$asistencia_miles)), type="resp"), add=TRUE, col=9, lwd=1)
legend("topleft", c("Tasas (PO)", "Tasas(BN)", "Poisson", "Binomial negativa"),
       col = c(3,2,5,9), lwd = c(2,2,2,2), lty = c(1,1,1,1))



# Gráfica comparativa de dos modelos que se ajustan bien, pero no brindan  resultados comparables
plot(data$inv_social_millones, data$num_arrestos,
     xlab = "Inversión social (millones)",
     ylab = "Asistencia (miles)",
     pch = 20, col = "black")

curve(predict(poisson_model, data.frame(inv_social_millones=x, asistencia_miles=mean(sample_imp5$asistencia_miles)), type="resp"), add=TRUE, col=2, lwd=1)
curve(predict(bn_model, data.frame(inv_social_millones=x, asistencia_miles=mean(sample_imp5$asistencia_miles)), type="response"), add=TRUE, col=5, lwd=1)
legend("topleft", c("Poisson", "Binomial Negativa"),
       col = c(2,5), lwd = c(2,2), lty = c(1,1))





# Gráfica comparativa de dos modelos de tasas
plot(data$inv_social_millones, data$num_arrestos,
     xlab = "Inversión social (millones)",
     ylab = "Asistencia (miles)",
     pch = 20, col = "black")

curve(predict(tasa_model, data.frame(inv_social_millones=x, asistencia_miles=mean(sample_imp5$asistencia_miles)), type="resp"), add=TRUE, col=2, lwd=1)
curve(predict(tasa_disp_model, data.frame(inv_social_millones=x, asistencia_miles=mean(sample_imp5$asistencia_miles)), type="response"), add=TRUE, col=5, lwd=1)
legend("topleft", c("Tasa (PO)", "Tasa (BN)"),
       col = c(2,5), lwd = c(2,2), lty = c(1,1))





# Gráfica de los 2 modelos con menor AIC
plot(data$inv_social_millones, data$num_arrestos,
     xlab = "Inversión social (millones)",
     ylab = "Asistencia (miles)",
     pch = 20, col = "black")

curve(predict(tasa_disp_model, data.frame(inv_social_millones=x, asistencia_miles=mean(sample_imp5$asistencia_miles)), type="resp"), add=TRUE, col=2, lwd=1)
curve(predict(bn_model, data.frame(inv_social_millones=x, asistencia_miles=mean(sample_imp5$asistencia_miles)), type="response"), add=TRUE, col=5, lwd=1)
legend("topleft", c("Tasas (BN)", "Binomial Negativa"),
       col = c(2,5), lwd = c(2,2), lty = c(1,1))




# Gráfica del modelo seleccionado 
plot(data$inv_social_millones, data$num_arrestos,
     xlab = "Inversión social (millones)",
     ylab = "Asistencia (miles)",
     pch = 20, col = "black")

curve(predict(bn_model, data.frame(inv_social_millones=x, asistencia_miles=mean(sample_imp5$asistencia_miles)), type="response"), add=TRUE, col=3, lwd=1)
legend("topleft", c("Tasas (BN)"),col = c(3), lwd = c(2), lty = c(1))


























