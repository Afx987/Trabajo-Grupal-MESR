# 02_ONG.R - Agrupamiento de suelos
# Ejecutar desde la carpeta que contiene ONG.csv.
if (!requireNamespace("cluster", quietly = TRUE))
  stop("Instalar cluster: install.packages('cluster')")
dir.create("resultados", showWarnings = FALSE)
ong <- read.csv2("ONG.csv", header = TRUE, check.names = FALSE)
variables <- c("salinidad", "pH", "K", "Na", "Zn")
suelo <- ong[, variables, drop = FALSE]
stopifnot(nrow(suelo) == 45L, all(vapply(suelo, is.numeric, logical(1))),
          !anyNA(suelo), all(vapply(suelo, sd, numeric(1)) > 0))
z <- scale(suelo)
d <- dist(z, method = "euclidean")

# a) K-medias. Biomasa no se usa: no figura en las variables solicitadas.
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(123)
modelos <- lapply(1:10, function(k)
  kmeans(z, centers = k, nstart = 300, iter.max = 1000,
         algorithm = "Hartigan-Wong"))
wss <- vapply(modelos, function(m) m$tot.withinss, numeric(1))
sil <- c(NA_real_, vapply(modelos[-1], function(m)
  mean(cluster::silhouette(m$cluster, d)[, "sil_width"]), numeric(1)))
evaluacion <- data.frame(k = 1:10, WSS = wss, Silueta = sil)
print(evaluacion)
write.csv(evaluacion, "resultados/Tabla_03_Evaluacion_Clusters.csv", row.names = FALSE)
k <- 4L
cat("K seleccionado:", k, "; maximo de silueta:", which.max(sil), "\n")

png("resultados/Figura_02_Seleccion_Clusters.png", width = 2200, height = 1100, res = 180)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
plot(1:10, wss, type = "b", pch = 19, col = "steelblue",
     xlab = "N\u00famero de grupos", ylab = "Suma de cuadrados intragrupo",
     main = "M\u00e9todo del codo", xaxt = "n")
axis(1, 1:10); abline(v = k, col = "firebrick", lty = 2)
plot(2:10, sil[2:10], type = "b", pch = 19, col = "darkgreen",
     xlab = "N\u00famero de grupos", ylab = "Silueta promedio",
     main = "Silueta promedio", xaxt = "n")
axis(1, 2:10); abline(v = k, col = "firebrick", lty = 2)
dev.off()

# b) Agrupamiento jerarquico: distancia euclidiana y enlace completo.
hc <- hclust(d, method = "complete")
hj <- cutree(hc, k = k)
png("resultados/Figura_03_Dendrograma_ONG.png", width = 2400, height = 1400, res = 200)
plot(hc, main = "Agrupamiento jer\u00e1rquico: enlace completo", xlab = "Muestras de suelo",
     ylab = "Distancia euclidiana", sub = "", hang = -1, cex = 0.8)
rect.hclust(hc, k = k, border = c("steelblue", "darkgreen", "orange", "firebrick"))
dev.off()

# c) Comparacion. Se renombran grupos por pH medio ascendente;
#    el numero de grupo es arbitrario y no cambia los resultados.
canon <- function(grupos) {
  medias <- tapply(suelo$pH, grupos, mean)
  as.integer(match(as.character(grupos), names(sort(medias))))
}
gk <- canon(modelos[[k]]$cluster)
gj <- canon(hj)
perfiles <- aggregate(suelo, list(Cluster = gk), mean)
perfiles$n <- as.integer(table(gk)[as.character(perfiles$Cluster)])
perfiles <- perfiles[, c("Cluster", "n", variables)]
print(perfiles)
tabla <- table(Kmedias = gk, Jerarquico = gj)
print(tabla)
comb2 <- function(x) x * (x - 1) / 2
a <- sum(comb2(tabla)); b <- sum(comb2(rowSums(tabla)))
c <- sum(comb2(colSums(tabla))); total <- comb2(sum(tabla))
esp <- b * c / total
den <- (b + c) / 2 - esp
ari <- if (den == 0) NA_real_ else (a - esp) / den
cat("Indice Rand ajustado:", ari, "\n")
write.csv(perfiles, "resultados/Tabla_04_Perfiles_ONG.csv", row.names = FALSE)
write.csv(tabla, "resultados/Tabla_05_Comparacion_Clusters.csv")
write.csv(data.frame(ARI = ari), "resultados/ONG_ARI.csv", row.names = FALSE)
write.csv(data.frame(Muestra = seq_len(nrow(suelo)), Kmedias = gk,
                     Jerarquico = gj), "resultados/ONG_asignaciones.csv", row.names = FALSE)
capture.output(sessionInfo(), file = "resultados/ONG_sesion.txt")
