# 01_TELCO.R - Clasificacion supervisada
# Ejecutar desde la carpeta que contiene telco.csv.
if (!requireNamespace("rpart", quietly = TRUE))
  stop("Instalar rpart: install.packages('rpart')")
dir.create("resultados", showWarnings = FALSE)

telco <- read.table("telco.csv", header = TRUE, sep = ";", dec = ".",
                    stringsAsFactors = FALSE, check.names = FALSE)
stopifnot(nrow(telco) == 7043L, !anyNA(telco),
          !anyDuplicated(telco$CustomerID), all(telco$Churn %in% c("No", "Yes")))
telco$CustomerID <- NULL
telco[] <- lapply(telco, function(x) if (is.character(x)) factor(x) else x)
telco$SeniorCitizen <- factor(telco$SeniorCitizen)
telco$Churn <- factor(telco$Churn, levels = c("No", "Yes"))

# a) Particion reproducible
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(123)
idx <- sample(seq_len(nrow(telco)), floor(0.70 * nrow(telco)))
entrenamiento <- telco[idx, , drop = FALSE]
prueba <- telco[-idx, , drop = FALSE]
stopifnot(nrow(entrenamiento) == 4930L, nrow(prueba) == 2113L)
distribucion <- rbind(Total = table(telco$Churn),
                     Entrenamiento = table(entrenamiento$Churn),
                     Prueba = table(prueba$Churn))
print(distribucion)
print(round(prop.table(table(telco$Contract, telco$Churn), 1), 4))
write.csv(distribucion, "resultados/TELCO_distribucion.csv")

# b) Arbol CART: todos los predictores explicativos.
set.seed(123)
modelo <- rpart::rpart(Churn ~ ., data = entrenamiento, method = "class",
                       parms = list(split = "gini"),
                       control = rpart::rpart.control(cp = 0.01,
                         minsplit = 20, minbucket = 7, xval = 10))
print(modelo)
rpart::printcp(modelo)
print(modelo$variable.importance)
write.csv(as.data.frame(modelo$cptable), "resultados/TELCO_cp.csv")
capture.output(print(modelo), print(modelo$variable.importance),
               file = "resultados/TELCO_reglas.txt")
saveRDS(modelo, "resultados/TELCO_modelo.rds")

# c) Representaci\u00f3n gr\u00e1fica en espa\u00f1ol, sin modificar el modelo entrenado.
# rpart.plot se necesita para traducir las etiquetas de cada nodo y rama.
if (!requireNamespace("rpart.plot", quietly = TRUE))
  stop("Instalar rpart.plot: install.packages('rpart.plot')")

diccionario <- c(
  "No internet service" = "Sin servicio de internet",
  "No phone service" = "Sin servicio telef\u00f3nico",
  "Bank transfer (automatic)" = "Transferencia bancaria autom\u00e1tica",
  "Credit card (automatic)" = "Tarjeta de cr\u00e9dito autom\u00e1tica",
  "Electronic check" = "Cheque electr\u00f3nico",
  "Mailed check" = "Cheque por correo",
  "Month-to-month" = "Mensual",
  "One year" = "Anual",
  "Two year" = "Bienal",
  "Fiber optic" = "Fibra \u00f3ptica",
  "Female" = "Femenino", "Male" = "Masculino",
  "SeniorCitizen" = "Adulto mayor",
  "MonthlyCharges" = "Cargo mensual",
  "InternetService" = "Servicio de internet",
  "PaperlessBilling" = "Facturaci\u00f3n electr\u00f3nica",
  "DeviceProtection" = "Protecci\u00f3n de dispositivos",
  "StreamingMovies" = "Pel\u00edculas en l\u00ednea",
  "StreamingTV" = "Televisi\u00f3n en l\u00ednea",
  "OnlineSecurity" = "Seguridad en l\u00ednea",
  "OnlineBackup" = "Respaldo en l\u00ednea",
  "MultipleLines" = "L\u00edneas m\u00faltiples",
  "PhoneService" = "Servicio telef\u00f3nico",
  "PaymentMethod" = "M\u00e9todo de pago",
  "TechSupport" = "Soporte t\u00e9cnico",
  "Dependents" = "Dependientes",
  "Partner" = "Pareja",
  "Gender" = "G\u00e9nero",
  "Tenure" = "Antig\u00fcedad (meses)",
  "Contract" = "Tipo de contrato",
  "Churn" = "Cancelaci\u00f3n del servicio"
)

traducir_divisiones <- function(x, labs, digits, varlen, faclen) {
  for (clave in names(diccionario))
    labs <- gsub(clave, diccionario[[clave]], labs, fixed = TRUE)
  labs <- gsub("\\bYes\\b", "S\u00ed", labs, perl = TRUE)
  labs <- gsub("Adulto mayor = 0", "Adulto mayor = No", labs, fixed = TRUE)
  labs <- gsub("Adulto mayor = 1", "Adulto mayor = S\u00ed", labs, fixed = TRUE)
  labs
}

traducir_nodos <- function(x, labs, digits, varlen) {
  labs <- gsub("\\bNo\\b", "Permanece", labs, perl = TRUE)
  labs <- gsub("\\bYes\\b", "Cancela", labs, perl = TRUE)
  labs
}

png("resultados/Figura_01_Arbol_TELCO.png", width = 2800,
    height = 1800, res = 200)
tryCatch({
  rpart.plot::rpart.plot(modelo, type = 2, extra = 104,
    varlen = 0, faclen = 0, fallen.leaves = TRUE,
    yes.text = "S\u00ed", no.text = "No",
    split.fun = traducir_divisiones, node.fun = traducir_nodos,
    main = "\u00c1rbol de decisi\u00f3n: cancelaci\u00f3n del servicio TELCO")
}, finally = dev.off())

# d) Evaluacion exclusivamente en testeo
pred <- factor(predict(modelo, newdata = prueba, type = "class"),
               levels = c("No", "Yes"))
mc <- table(Real = prueba$Churn, Prediccion = pred)
VN <- mc["No", "No"]; FP <- mc["No", "Yes"]
FN <- mc["Yes", "No"]; VP <- mc["Yes", "Yes"]
safe <- function(a, b) if (b == 0) NA_real_ else a / b
precision <- safe(VP, VP + FP); sensibilidad <- safe(VP, VP + FN)
metricas <- data.frame(Indicador = c("Exactitud", "Precision", "Sensibilidad",
                                     "Especificidad", "F1", "Base mayoritaria"),
  Valor = c(safe(VP + VN, sum(mc)), precision, sensibilidad,
            safe(VN, VN + FP), safe(2 * precision * sensibilidad, precision + sensibilidad),
            mean(prueba$Churn == "No")))
print(mc)
print(metricas)
write.csv(mc, "resultados/Tabla_02_Matriz_Confusion.csv")
write.csv(metricas, "resultados/TELCO_metricas.csv", row.names = FALSE)
capture.output(sessionInfo(), file = "resultados/TELCO_sesion.txt")
