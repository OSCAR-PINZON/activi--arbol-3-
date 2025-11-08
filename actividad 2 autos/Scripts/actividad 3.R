# PUNTO 1 - Cargar librerías y set de datos
# -------------------------


install.packages("tidyverse")

library(tidyverse)

# PUNTO 2 - Exploración de los datos
# ----------------------------------

# Ver las primeras filas
head(car_data)

# Ver la estructura del dataset
glimpse(car_data)

# Resumen de datos
summary(car_data)

# Dimensiones (filas y columnas)
dim(car_data)

# Nombres de las columnas
names(car_data)

# Comprobar si hay valores faltantes
sum(is.na(car_data))


# Ver los nombres exactos de las columnas del archivo car.csv
names(car_data)


# --- PUNTO 3: Preparar set de datos ---
# Volvemos a cargar el dataset, esta vez indicando que no tiene encabezado
car_data <- read.csv("datos/car.csv", header = FALSE)

# Asignamos los nombres correctos de las columnas
colnames(car_data) <- c("buying", "maint", "doors", "persons", "lug_boot", "safety", "class")

# ✅ Verificamos estructura
str(car_data)

# 1️⃣ Verificamos si hay valores faltantes
sum(is.na(car_data))

# 2️⃣ Convertimos las variables categóricas a tipo factor
car_data <- car_data %>%
  mutate(
    buying = as.factor(buying),
    maint = as.factor(maint),
    doors = as.factor(doors),
    persons = as.factor(persons),
    lug_boot = as.factor(lug_boot),
    safety = as.factor(safety),
    class = as.factor(class)
  )

# ✅ Confirmamos que la conversión fue correcta
str(car_data)


# --- PUNTO 4: Crear particiones de la muestra ---
# Instalamos y cargamos la librería necesaria
install.packages("caTools")
library(caTools)

# Fijamos semilla para reproducibilidad
set.seed(123)

# Creamos la partición (70% entrenamiento, 30% prueba)
split <- sample.split(car_data$class, SplitRatio = 0.7)

# 4a️⃣ Conjunto de entrenamiento
train_set <- subset(car_data, split == TRUE)

# 4b️⃣ Conjunto de prueba
test_set <- subset(car_data, split == FALSE)

# ✅ Verificamos tamaños de cada conjunto
nrow(train_set)
nrow(test_set)

# ✅ Confirmamos proporción
prop.table(table(train_set$class))
prop.table(table(test_set$class))




# --- PUNTO 5: Crear y entrenar el modelo ---
# Instalamos y cargamos librerías necesarias
install.packages("rpart")
install.packages("rpart.plot")

library(rpart)
library(rpart.plot)

# Creamos el modelo de árbol de decisión
modelo1 <- rpart(class ~ ., data = train_set, method = "class")

# Mostramos un resumen del modelo
summary(modelo1)

# Graficamos el árbol de decisión
rpart.plot(modelo1, main = "Modelo 1 - Árbol de decisión", extra = 106)


# PUNTO 7 - Evaluar resultados con matriz de confusión
# ----------------------------------------------------

# 1️⃣ Predecimos las clases del conjunto de prueba
predicciones <- predict(modelo1, test_set, type = "class")

# 2️⃣ Generamos la matriz de confusión
confusion_matrix <- table(Real = test_set$class, Predicho = predicciones)
print(confusion_matrix)

# 3️⃣ Calculamos la exactitud (accuracy)
accuracy <- mean(predicciones == test_set$class)
cat("Precisión del modelo:", round(accuracy * 100, 2), "%\n")

# 4️⃣ Si deseas métricas más completas (opcional):
# install.packages("caret")  # solo si no lo tienes
library(caret)
confusionMatrix(confusion_matrix)

# Instalar el paquete (solo una vez)
install.packages("caret")

# Cargarlo
library(caret)

# Volvemos a generar la matriz de confusión avanzada
confusionMatrix(confusion_matrix)

# -------------------------------
# PUNTO 8 - Comparar tres modelos
# -------------------------------

# ⚙️ Modelo 1
set.seed(123)
split1 <- sample.split(car_data$class, SplitRatio = 0.7)
train1 <- subset(car_data, split1 == TRUE)
test1  <- subset(car_data, split1 == FALSE)
modelo1 <- rpart(class ~ ., data = train1, method = "class")
pred1 <- predict(modelo1, test1, type = "class")
acc1 <- mean(pred1 == test1$class)
cat("Precisión Modelo 1:", round(acc1 * 100, 2), "%\n")

# ⚙️ Modelo 2
set.seed(321)
split2 <- sample.split(car_data$class, SplitRatio = 0.7)
train2 <- subset(car_data, split2 == TRUE)
test2  <- subset(car_data, split2 == FALSE)
modelo2 <- rpart(class ~ ., data = train2, method = "class")
pred2 <- predict(modelo2, test2, type = "class")
acc2 <- mean(pred2 == test2$class)
cat("Precisión Modelo 2:", round(acc2 * 100, 2), "%\n")

# ⚙️ Modelo 3
set.seed(456)
split3 <- sample.split(car_data$class, SplitRatio = 0.7)
train3 <- subset(car_data, split3 == TRUE)
test3  <- subset(car_data, split3 == FALSE)
modelo3 <- rpart(class ~ ., data = train3, method = "class")
pred3 <- predict(modelo3, test3, type = "class")
acc3 <- mean(pred3 == test3$class)
cat("Precisión Modelo 3:", round(acc3 * 100, 2), "%\n")

# 📊 Comparación general
resultados <- data.frame(
  Modelo = c("Modelo 1", "Modelo 2", "Modelo 3"),
  Precision = c(acc1, acc2, acc3)
)

print(resultados)
