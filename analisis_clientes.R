# ==============================================================================
# 1. Carga del dataset
# ==============================================================================
# Ya vemos el archivo en tu panel de archivos, cargamos los datos
df <- read.csv("Mall_Customers.csv")
head(df) # Examina las primeras filas

# ==============================================================================
# 2. Exploración y limpieza de datos
# ==============================================================================
dim(df) # Dimensiones
str(df) # Características de las columnas
summary(df) # Resumen estadístico

# Renombrar columnas para facilitar manejo
colnames(df) <- c("CustomerID", "Genre", "Age", "Income", "Score")

# Codificar Genre (Male=1, Female=0)
df$Genre <- ifelse(df$Genre == "Male", 1, 0)

# Normalizar variables numéricas clave
df_scaled <- scale(df[, c("Income", "Score")])

# ==============================================================================
# 3. Exploración de variables
# ==============================================================================
library(ggplot2)
# Histograma de edad
ggplot(df, aes(x=Age)) + 
  geom_histogram(binwidth=5, fill="blue", color="white") + 
  labs(title="Distribución de Edad", x="Edad", y="Frecuencia")

# Boxplot de ingresos
ggplot(df, aes(y=Income)) + 
  geom_boxplot(fill="green") + 
  labs(title="Boxplot de Ingresos", y="Ingreso Anual")

# ==============================================================================
# 4. Entrenamiento de modelos de clustering
# ==============================================================================
# --- K-Means ---
set.seed(123) # Para resultados reproducibles
wss <- sapply(2:6, function(k) kmeans(df_scaled, k, nstart=25)$tot.withinss)
plot(2:6, wss, type="b", pch=19, frame=FALSE, xlab="Núm clusters", ylab="Suma cuadrados interna")

# Suponiendo que el codo está en 5 clusters
km.res <- kmeans(df_scaled, centers=5, nstart=25)
df$ClusterKM <- as.factor(km.res$cluster)

# --- Clustering Jerárquico ---
dist_matrix <- dist(df_scaled, method="euclidean")
hc.res <- hclust(dist_matrix, method="ward.D")
plot(hc.res) # Dendrograma
df$ClusterHC <- as.factor(cutree(hc.res, k=5)) # Cortar en 5 clusters

# ==============================================================================
# 5. Evaluación de modelos
# ==============================================================================
library(cluster)
silKM <- silhouette(km.res$cluster, dist_matrix)
cat("Silueta promedio K-Means:", mean(silKM[,3]), "\n")

silHC <- silhouette(cutree(hc.res, k=5), dist_matrix)
cat("Silueta promedio Jerárquico:", mean(silHC[,3]), "\n")

# ==============================================================================
# 6. Análisis descriptivo de segmentos
# ==============================================================================
# Perfiles promedio por cluster (K-Means)
aggregate(df[, c("Age", "Income", "Score")], by=list(Cluster=df$ClusterKM), mean)

# ==============================================================================
# 7. Visualización
# ==============================================================================
# Gráfico de dispersión K-Means
ggplot(df, aes(x=Income, y=Score, color=ClusterKM)) +
  geom_point(size=3) +
  labs(title="Clusters K-Means", x="Ingreso Anual", y="Puntuación de Gasto")

# Gráfico de dispersión Jerárquico
ggplot(df, aes(x=Income, y=Score, color=ClusterHC)) +
  geom_point(size=3) +
  labs(title="Clusters Jerárquico", x="Ingreso Anual", y="Puntuación de Gasto")
# ==============================================================================
# 1. Carga del dataset (Lo que ya ejecutaste)
# ==============================================================================
df <- read.csv("Mall_Customers.csv")
head(df)

# ==============================================================================
# 2. Exploración y limpieza de datos (ESTO ES LO QUE DEBES EJECUTAR AHORA)
# ==============================================================================
dim(df) 
str(df) 
summary(df) 

# Renombrar columnas
colnames(df) <- c("CustomerID", "Genre", "Age", "Income", "Score")

# Codificar Genre (Male=1, Female=0)
df$Genre <- ifelse(df$Genre == "Male", 1, 0)

# Normalizar variables numéricas
df_scaled <- scale(df[, c("Income", "Score")])
# ==============================================================================
# 3. Exploración de variables
# ==============================================================================
library(ggplot2)

# Histograma de edad
ggplot(df, aes(x=Age)) + 
  geom_histogram(binwidth=5, fill="blue", color="white") + 
  labs(title="Distribución de Edad", x="Edad", y="Frecuencia")

# Boxplot de ingresos
ggplot(df, aes(y=Income)) + 
  geom_boxplot(fill="green") + 
  labs(title="Boxplot de Ingresos", y="Ingreso Anual")
# ==============================================================================
# 4. Entrenamiento de modelos de clustering - Parte 1: K-Means
# ==============================================================================
set.seed(123) # Para que siempre salga el mismo resultado
wss <- sapply(2:6, function(k) kmeans(df_scaled, k, nstart=25)$tot.withinss)

# Gráfico del Codo
plot(2:6, wss, type="b", pch=19, frame=FALSE, 
     xlab="Número de clusters", ylab="Suma cuadrados interna",
     main="Método del Codo")
# ==============================================================================
# 5. K-Means Final y Visualización
# ==============================================================================
# Entrenar el modelo con 5 clusters
km.res <- kmeans(df_scaled, centers=5, nstart=25)

# Añadir los resultados del cluster al dataset original
df$ClusterKM <- as.factor(km.res$cluster)

# Visualización de los 5 clusters
library(ggplot2)
ggplot(df, aes(x=Income, y=Score, color=ClusterKM)) +
  geom_point(size=3) +
  labs(title="Segmentación de Clientes (K-Means)", 
       x="Ingreso Anual", 
       y="Puntuación de Gasto",
       color="Cluster") +
  theme_minimal()
# ==============================================================================
# 6. Clustering Jerárquico
# ==============================================================================
# Crear la matriz de distancias
dist_matrix <- dist(df_scaled, method="euclidean")

# Aplicar clustering jerárquico (método Ward)
hc.res <- hclust(dist_matrix, method="ward.D")

# Visualizar el dendrograma
plot(hc.res, main="Dendrograma", xlab="", sub="", cex=0.6)

# Cortar el árbol en 5 clusters
df$ClusterHC <- as.factor(cutree(hc.res, k=5))

# ==============================================================================
# 7. Evaluación: Comparación de modelos
# ==============================================================================
library(cluster)

# Calcular silueta para K-Means
silKM <- silhouette(as.numeric(df$ClusterKM), dist_matrix)
cat("Silueta promedio K-Means:", mean(silKM[,3]), "\n")

# Calcular silueta para Jerárquico
silHC <- silhouette(as.numeric(df$ClusterHC), dist_matrix)
cat("Silueta promedio Jerárquico:", mean(silHC[,3]), "\n")

# ==============================================================================
# 8. Guardar y Entregar (GitHub)
# ==============================================================================
# Guarda tu script .R (File -> Save)
# Sube el archivo .R a tu repositorio de GitHub.