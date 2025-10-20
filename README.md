# Evaluaci-n-hackaton
---
title: "Informe"
author: "Sofia Yánez"
output:
  rmarkdown::html_document:
    toc: true
    toc_depth: 3
    df_print: paged
    theme: flatly
    highlight: tango
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = FALSE, warning = FALSE, message = FALSE)
set.seed(1234)
```

```{r paquetes}
pkgs <- c("sf","spdep","spatialreg","vioplot","corrplot","ggplot2","scales","dplyr","maps")
to_install <- setdiff(pkgs, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install, repos = "https://cloud.r-project.org", dep = TRUE)
lapply(pkgs, library, character.only = TRUE)
```

# 1) Datos 

```{r generar-datos}
n <- 300
lon <- runif(n, -82.0, -75.0)
lat <- runif(n,  -6.0,   1.5)
temp <- 22 + 0.6*(lat - mean(lat)) - 0.15*(lon - mean(lon)) + rnorm(n, 0, 0.8)
chl  <- exp(rnorm(n, mean = log(0.7 + 0.1*(1.5 - lat)), sd = 0.45))
alt  <- 40 + 1.2*(lat - mean(lat)) + rnorm(n, 0, 10)

dm <- data.frame(
  lon = round(lon, 4),
  lat = round(lat, 4),
  temperatura = round(temp, 2),
  clorofila   = round(chl, 3),
  altura      = round(alt, 2)
)

write.csv(dm, "datos_marinos_nuevos.csv", row.names = FALSE)
head(dm)
summary(dm)
```

# 2) Información
El histograma (izquierda) muestra una distribución unimodal concentrada alrededor de ~22 °C, con la mayor parte de observaciones entre 21 y 24 °C; los pocos valores en los extremos (≈18–19 °C y 25–26 °C) sugieren una cola derecha suave (ligera asimetría positiva). El boxplot (derecha) confirma esa lectura: la mediana se sitúa cerca de 22 °C, el rango intercuartílico (IQR) abarca aproximadamente 21–23,5 °C (variabilidad moderada) y no se observan valores atípicos marcados, pues los bigotes incluyen los extremos. En conjunto, los datos indican un régimen térmico templado, con dispersión controlada y leve tendencia a valores algo más altos.
Las otras dos gráficas describen la clorofila con una distribución asimétrica a la derecha. El histograma concentra la mayoría de observaciones entre ~0.6–1.6 mg m⁻³, con una cola larga que se extiende hasta ~4–5 mg m⁻³, indicando eventos puntuales de valores altos. El boxplot confirma una mediana cercana a 1 mg m⁻³, un IQR estrecho (variabilidad moderada en el rango típico) y la presencia de outliers altos por encima del bigote superior. En conjunto, sugiere un régimen de clorofila usualmente bajo-moderado con picos locales/episódicos; para análisis estadísticos o modelos, puede ser útil aplicar transformación log y/o métodos robustos.

```{r hist-box}
op <- par(mfrow = c(1,2))
hist(dm$temperatura, col = "lightblue", main = "Temperatura", xlab = "°C")
boxplot(dm$temperatura, horizontal = TRUE, col = "plum", main = "")
par(op)

op <- par(mfrow = c(1,2))
hist(dm$clorofila, col = "darkseagreen", main = "Clorofila", xlab = "mg m^-3")
boxplot(dm$clorofila, horizontal = TRUE, col = "plum", main = "")
par(op)

op <- par(mfrow = c(1,2))
hist(dm$altura, col = "lightpink", main = "Altura", xlab = "m")
boxplot(dm$altura, horizontal = TRUE, col = "plum", main = "")
par(op)
```


Las dos figuras caracterizan la altura. El histograma muestra una distribución unimodal y casi simétrica, concentrada entre ~30 y 50 m, con mayor frecuencia alrededor de 40–45 m. El boxplot respalda esta lectura: la mediana se sitúa cerca de 40 m, el IQR es moderado (aprox. 30–45 m) y aparecen pocos valores atípicos en ambos extremos (≈<15 m y >60 m). En conjunto, la variable presenta variabilidad acotada alrededor de un nivel medio-alto, sin evidencia de multimodalidad ni sesgos marcados.


```{r violines}
par(mfrow=c(1,3))
vioplot(dm$temperatura, col="lightblue", main="Temperatura", horizontal=TRUE)
vioplot(dm$clorofila,  col="darkseagreen", main="Clorofila")
vioplot(dm$altura,     col="lightpink",    main="Altura")
par(mfrow=c(1,1))
```


En cada panel, el contorno muestra la densidad (qué tan concentrados están los valores), el punto blanco indica la mediana, la barra negra es el IQR (25–75 %) y la línea delgada vertical extiende a los valores adyacentes.

Temperatura: distribución casi simétrica y unimodal centrada cerca de 22 °C; el IQR es estrecho → variabilidad moderada y pocos extremos.

Clorofila: densidad muy asimétrica a la derecha con un IQR pequeño alrededor de ~0.8–1.2 mg m⁻³ y una cola larga hacia valores altos → frecuentes niveles bajos/moderados con picos ocasionales.

Altura: distribución más ancha, centrada ~40 m; IQR mayor que en temperatura → dispersión relativamente alta, aunque sin multimodalidad clara.

En conjunto: temperatura estable alrededor de 22 °C, clorofila con episodios altos esporádicos, y altura con la mayor variabilidad de las tres.

# 3) Correlaciones

Las dos figuras muestran cómo se relacionan temperatura, clorofila y altura. El scatterplot matrix revela nubes sin patrones fuertes salvo entre temperatura y clorofila, donde la pendiente es descendente; esto coincide con el mapa de correlaciones, que reporta una correlación negativa moderada (≈ −0.37): a mayor temperatura, la clorofila tiende a disminuir, consistente con aguas más estratificadas y menos nutrientes en superficie (menos fitoplancton). En cambio, las asociaciones temperatura–altura (≈ +0.20) y clorofila–altura (≈ −0.16) son débiles, por lo que no sugieren un patrón claro.


```{r correlacion}
num <- dm[, c("temperatura","clorofila","altura")]
(cor_mat <- cor(num))
pairs(num, pch=19, col=scales::alpha("tan", 0.6))
corrplot(cor_mat, method = "circle", type = "upper",
         col = colorRampPalette(c("orangered","white","mediumseagreen"))(200),
         tl.col = "gray20", tl.srt = 45, addCoef.col = "gray10", number.cex = 0.8)
```

# 4) Mapa simple y por variable

El mapa muestra los puntos muestreados coloreados por Altura (m): los tonos rojizos indican valores más altos y los celestes/grises valores bajos. Se observa un predominio de alturas medias-altas (≈30–60 m) distribuidas a lo largo del dominio, con pocos valores bajos concentrados en unos sitios puntuales. No se aprecia un gradiente espacial fuerte latitudinal o longitudinal; más bien hay variación local con posibles agrupamientos de valores altos y bajos. Para confirmar esa estructura espacial sería conveniente aplicar autocorrelación global/local (Moran’s I y LISA) sobre esta variable.

```{r mapa-simple}
xlim <- range(dm$lon) + c(-0.3, 0.3)
ylim <- range(dm$lat) + c(-0.3, 0.3)

ggplot() +
  borders("world", xlim = xlim, ylim = ylim, fill = "gray90", colour = "gray70") +
  geom_point(data = dm, aes(lon, lat, colour = altura), size = 2) +
  scale_color_gradient(low = "lightblue", high = "darkred") +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  labs(x = "Lon", y = "Lat", colour = "Altura (m)", title = "Altura (puntos)") +
  theme_minimal()
```

```{r mapa-otras}
ggplot() +
  borders("world", xlim = xlim, ylim = ylim, fill = "gray90", colour = "gray70") +
  geom_point(data = dm, aes(lon, lat, colour = temperatura), size = 2) +
  scale_color_viridis_c() +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  labs(x="Lon", y="Lat", colour="Temp (°C)", title="Temperatura (puntos)") +
  theme_minimal()

ggplot() +
  borders("world", xlim = xlim, ylim = ylim, fill = "gray90", colour = "gray70") +
  geom_point(data = dm, aes(lon, lat, colour = clorofila), size = 2) +
  scale_color_gradient(low = "lightblue", high = "darkred") +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  labs(x="Lon", y="Lat", colour="Clorofila", title="Clorofila (puntos)") +
  theme_minimal()
```

# 5) Cuantiles (cuartiles y deciles)

```{r cuantiles}
ggplot(dm, aes(lon, lat)) +
  borders("world", xlim = xlim, ylim = ylim, fill="gray90", colour="gray70") +
  geom_point(aes(color = cut_number(altura, n = 4)), size = 2) +
  scale_color_brewer(palette = "RdYlBu", name = "Cuartiles") +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  labs(title = "Altura por cuartiles", x = "Lon", y = "Lat") +
  theme_minimal()

ggplot(dm, aes(lon, lat)) +
  borders("world", xlim = xlim, ylim = ylim, fill="gray90", colour="gray70") +
  geom_point(aes(color = cut_number(temperatura, n = 10)), size = 2) +
  scale_color_brewer(palette = "RdYlBu", name = "Deciles") +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  labs(title = "Temperatura por deciles", x = "Lon", y = "Lat") +
  theme_minimal()
```

# 6) Bivariado

```{r bivariado}
ggplot(dm, aes(lon, lat)) +
  borders("world", xlim = xlim, ylim = ylim, fill="gray90", colour="gray70") +
  geom_point(aes(size = altura, color = temperatura), alpha = 0.7) +
  scale_color_viridis_c() +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  theme_minimal() +
  labs(title = "Bivariado: tamaño=Altura, color=Temperatura", x = "Lon", y = "Lat", color = "Temp", size = "Altura")
```

# 7) Vecindad y LISA (outliers locales)

```{r vecinos}
coords <- as.matrix(dm[, c("lon","lat")])
nb_knn <- knn2nb(knearneigh(coords, k = 4))
par(mfrow=c(1,1))
plot(nb_knn, coords, col = "coral", pch = 19, cex = 0.6, main = "k-vecinos más cercanos (k=4)")
```

```{r lisa}
W <- nb2listw(nb_knn, style = "W")
lisa <- localmoran(dm$altura, W)

dm$lisa_cat <- NA
ref_val <- mean(dm$altura, na.rm = TRUE)
for (i in 1:nrow(dm)) {
  if (is.na(lisa[i,1])) { dm$lisa_cat[i] <- NA
  } else if (dm$altura[i] >= ref_val & lisa[i,1] > 0) {
    dm$lisa_cat[i] <- "High-High"
  } else if (dm$altura[i] < ref_val & lisa[i,1] > 0) {
    dm$lisa_cat[i] <- "Low-Low"
  } else if (dm$altura[i] >= ref_val & lisa[i,1] < 0) {
    dm$lisa_cat[i] <- "High-Low"
  } else {
    dm$lisa_cat[i] <- "Low-High"
  }
}
dm$lisa_cat <- factor(dm$lisa_cat, levels = c("High-High","Low-Low","High-Low","Low-High"))

ggplot(dm, aes(lon, lat)) +
  borders("world", xlim = xlim, ylim = ylim, fill="gray90", colour="gray70") +
  geom_point(aes(color = lisa_cat), size = 2.6) +
  scale_color_manual(values = c(
    "High-High" = "darkred",
    "Low-Low"   = "darkblue",
    "High-Low"  = "orange",
    "Low-High"  = "skyblue"
  ), na.translate = FALSE) +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  theme_minimal() +
  labs(title = "Outliers espaciales LISA (Altura)", x = "Lon", y = "Lat", color = "LISA")
```


```{r guardar}
saveRDS(list(datos = dm, nb = nb_knn, W = W, lisa = lisa), file = "informe_objetos_nuevos.rds")
```

# Apéndice 


```{r echo-setup, ref.label='setup', eval=FALSE, echo=TRUE}
```

```{r echo-paquetes, ref.label='paquetes', eval=FALSE, echo=TRUE}
```

```{r echo-generar-datos, ref.label='generar-datos', eval=FALSE, echo=TRUE}
```

```{r echo-hist-box, ref.label='hist-box', eval=FALSE, echo=TRUE}
```

```{r echo-violines, ref.label='violines', eval=FALSE, echo=TRUE}
```

```{r echo-correlacion, ref.label='correlacion', eval=FALSE, echo=TRUE}
```

```{r echo-mapa-simple, ref.label='mapa-simple', eval=FALSE, echo=TRUE}
```

```{r echo-mapa-otras, ref.label='mapa-otras', eval=FALSE, echo=TRUE}
```

```{r echo-cuantiles, ref.label='cuantiles', eval=FALSE, echo=TRUE}
```

```{r echo-bivariado, ref.label='bivariado', eval=FALSE, echo=TRUE}
```

```{r echo-vecinos, ref.label='vecinos', eval=FALSE, echo=TRUE}
```

```{r echo-lisa, ref.label='lisa', eval=FALSE, echo=TRUE}
```

```{r echo-guardar, ref.label='guardar', eval=FALSE, echo=TRUE}
```
