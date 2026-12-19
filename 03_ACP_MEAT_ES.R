# 03_ACP_MEAT.R - Analisis de componentes principales
# Ejecutar desde la carpeta que contiene meat.txt.
dir.create("resultados", showWarnings = FALSE)
meat <- read.table("meat.txt", header = TRUE, row.names = 1, check.names = FALSE)
stopifnot("fat" %in% names(meat))
x <- meat[, setdiff(names(meat), "fat"), drop = FALSE]
stopifnot(nrow(x) == 215L, ncol(x) == 100L,
          all(vapply(x, is.numeric, logical(1))), !anyNA(x))

# a) ACP de la matriz centrada. No se escala: todas las variables son
#    mediciones de absorbancia en la misma unidad.
acp <- prcomp(x, center = TRUE, scale. = FALSE)
v <- acp$sdev^2
p <- v / sum(v)
ac <- cumsum(p)
resultados <- data.frame(Componente = paste0("CP", seq_along(v)),
                         Varianza = v, Porcentaje = 100 * p,
                         Porcentaje_Acumulado = 100 * ac)
print(head(resultados, 10))
write.csv(resultados, "resultados/Tabla_06_Varianza_ACP.csv", row.names = FALSE)

# b) Numero de componentes por umbrales de varianza.
umbrales <- c(0.90, 0.95, 0.99)
k <- vapply(umbrales, function(u) which(ac >= u)[1], integer(1))
seleccion <- data.frame(Umbral = 100 * umbrales, Componentes = k,
                        Varianza_Acumulada = 100 * ac[k])
print(seleccion)
write.csv(seleccion, "resultados/ACP_seleccion.csv", row.names = FALSE)
png("resultados/Figura_04_Varianza_ACP.png", width = 2400, height = 1200, res = 200)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
plot(seq_along(p), 100 * p, type = "b", pch = 19, cex = 0.5,
     col = "steelblue", xlab = "Componente principal",
     ylab = "Varianza individual (%)", main = "Varianza explicada por componente (100 CP)")
zoom <- 1:10
plot(zoom, 100 * ac[zoom], type = "b", pch = 19, col = "darkgreen",
     xlab = "Componente principal", ylab = "Varianza acumulada (%)",
     ylim = c(95, 100), main = "Varianza acumulada (primeras 10 CP)",
     xaxt = "n")
axis(1, zoom)
abline(h = c(95, 99), col = c("firebrick", "orange"), lty = 2)
legend("bottomright", legend = c("Umbral del 95 %", "Umbral del 99 %"), lty = 2,
       col = c("firebrick", "orange"), bty = "n")
dev.off()
saveRDS(acp, "resultados/ACP_modelo.rds")
capture.output(sessionInfo(), file = "resultados/ACP_sesion.txt")
