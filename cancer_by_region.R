
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(tibble)
library(data.table)
library(readr)
library(arrowheadr)

setwd("~/Desktop/ANÁLISIS/ANILLO/ALL_CANCER_REGION")


data <- read.csv("data_2019_2024_edad.csv")



data$nationality_dic <- ifelse(data$NACIONALIDAD == "CHILE", "chilean", "non-chilean")


table(data$AÑO)



#data$RANGO_EDAD <- ifelse(data$EDAD <= 35, "18_34", "mayor_35")
data$RANGO_EDAD <- cut(
  data$EDAD,
  breaks = c(-Inf, 35, 51, Inf),
  labels = c("18_35", "36_50", "51_o_mas"),
  right = TRUE
)


table(data$COMUNA)

DPA2018 <- read.delim("DPA2018.txt", header=FALSE, comment.char="#")
colnames(DPA2018) <- as.character(unlist(DPA2018[1, ]))
DPA2018 <- DPA2018[-1, ]
rownames(DPA2018) <- NULL


colnames(DPA2018)[colnames(DPA2018) == "Nombre Comuna"] <- "nombrecomuna"


# Función para normalizar nombres de comunas, incluyendo la conversión de "CON CON" a "CONCON"
normalize_comuna <- function(comuna) {
  comuna <- as.character(comuna)
  
  # Limpia problemas de codificación antes de toupper()
  comuna <- iconv(comuna, from = "", to = "UTF-8", sub = "")
  
  comuna <- toupper(comuna)
  comuna <- iconv(comuna, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  comuna <- gsub("[^A-Z ]", "", comuna)
  comuna <- gsub("\\s+", " ", comuna)
  comuna <- trimws(comuna)
  
  comuna <- gsub("CON CON", "CONCON", comuna)
  comuna <- gsub("DESCONOCIDO", "IGNORADA", comuna)
  
  return(comuna)
}


# Normaliza las comunas en ambos datasets
data$COMUNA <- normalize_comuna(data$COMUNA)
DPA2018$nombrecomuna <- normalize_comuna(DPA2018$nombrecomuna)

# Vuelve a comparar después de normalizar
data_comunas <- unique(data$COMUNA)
dpa_comunas <- unique(DPA2018$nombrecomuna)

comunas_no_en_dpa <- setdiff(data_comunas, dpa_comunas)
comunas_no_en_data <- setdiff(dpa_comunas, data_comunas)

# Muestra los resultados después de normalizar
cat("Comunas en data pero no en DPA2018:\n")
print(comunas_no_en_dpa)

cat("\nComunas en DPA2018 pero no en data:\n")
print(comunas_no_en_data)

corregir_comuna_dpa <- function(x) {
  x <- ifelse(x == "CONCEPCIN", "CONCEPCION", x)
  x <- ifelse(x == "LOS LAMOS", "LOS ALAMOS", x)
  x <- ifelse(x == "HUALPN", "HUALPEN", x)
  x <- ifelse(x == "CAETE", "CANETE", x)
  x <- ifelse(x == "MULCHN", "MULCHEN", x)
  x <- ifelse(x == "LONGAV", "LONGAVI", x)
  x <- ifelse(x == "LOS NGELES", "LOS ANGELES", x)
  x <- ifelse(x == "RO CLARO", "RIO CLARO", x)
  x <- ifelse(x == "SANTA BRBARA", "SANTA BARBARA", x)
  x <- ifelse(x == "PEAFLOR", "PENAFLOR", x)
  x <- ifelse(x == "SAN JOAQUN", "SAN JOAQUIN", x)
  x <- ifelse(x == "ESTACIN CENTRAL", "ESTACION CENTRAL", x)
  x <- ifelse(x == "SAN RAMN", "SAN RAMON", x)
  x <- ifelse(x == "VIA DEL MAR", "VINA DEL MAR", x)
  x <- ifelse(x == "TIRA", "TIRUA", x)
  x <- ifelse(x == "QUILLN", "QUILLON", x)
  x <- ifelse(x == "IQUN", "NIQUEN", x)
  x <- ifelse(x == "VICUA", "VICUNA", x)
  x <- ifelse(x == "COMBARBAL", "COMBARBALA", x)
  x <- ifelse(x == "PUQUELDN", "PUQUELDON", x)
  x <- ifelse(x == "QUELLN", "QUELLON", x)
  x <- ifelse(x == "QUEILN", "QUEILEN", x)
  x <- ifelse(x == "CURACO DE VLEZ", "CURACO DE VELEZ", x)
  x <- ifelse(x == "UOA", "NUNOA", x)
  x <- ifelse(x == "AISN", "AISEN", x)
  x <- ifelse(x == "PEALOLN", "PENALOLEN", x)
  x <- ifelse(x == "CONCHAL", "CONCHALI", x)
  x <- ifelse(x == "MFIL", "MAFIL", x)
  x <- ifelse(x == "HUALA", "HUALANE", x)
  x <- ifelse(x == "RNQUIL", "RANQUIL", x)
  x <- ifelse(x == "DOIHUE", "DONIHUE", x)
  x <- ifelse(x == "CURACAUTN", "CURACAUTIN", x)
  x <- ifelse(x == "PUCN", "PUCON", x)
  x <- ifelse(x == "OLMU", "OLMUE", x)
  x <- ifelse(x == "LICANTN", "LICANTEN", x)
  x <- ifelse(x == "CONSTITUCIN", "CONSTITUCION", x)
  x <- ifelse(x == "CAMIA", "CAMINA", x)
  x <- ifelse(x == "MAULLN", "MAULLIN", x)
  x <- ifelse(x == "RO NEGRO", "RIO NEGRO", x)
  x <- ifelse(x == "CHAARAL", "CHANARAL", x)
  x <- ifelse(x == "RO BUENO", "RIO BUENO", x)
  x <- ifelse(x == "COLBN", "COLBUN", x)
  x <- ifelse(x == "REQUINOA", "REQUINOA", x)
  x <- ifelse(x == "PITRUFQUN", "PITRUFQUEN", x)
  x <- ifelse(x == "PURN", "PUREN", x)
  x <- ifelse(x == "VICHUQUN", "VICHUQUEN", x)
  x <- ifelse(x == "CURACAV", "CURACAVI", x)
  x <- ifelse(x == "AYSN", "AISEN", x)
  x <- ifelse(x == "SAN JOS DE MAIPO", "SAN JOSE DE MAIPO", x)
  x <- ifelse(x == "TRAIGUN", "TRAIGUEN", x)
  x <- ifelse(x == "VILCN", "VILCUN", x)
  x <- ifelse(x == "TOLTN", "TOLTEN", x)
  x <- ifelse(x == "LA UNIN", "LA UNION", x)
  x <- ifelse(x == "REQUNOA", "REQUINOA", x)
  x <- ifelse(x == "ALTO BIOBO", "ALTO BIOBIO", x)

  x <- ifelse(x == "ALHU", "ALHUE", x)
  x <- ifelse(x == "RO HURTADO", "RIO HURTADO", x)
  x <- ifelse(x == "ALTO BO BO", "ALTO BIOBIO", x)
  x <- ifelse(x == "SAN NICOLS", "SAN NICOLAS", x)
  x <- ifelse(x == "RO IBEZ", "RIO IBANEZ", x)
  x <- ifelse(x == "MACHAL", "MACHALI", x)
  x <- ifelse(x == "PUCHUNCAV", "PUCHUNCAVI", x)
  x <- ifelse(x == "COCHAM", "COCHAMO", x)
  x <- ifelse(x == "FUTALEUF", "FUTALEUFU", x)
  x <- ifelse(x == "HUALAIHU", "HUALAIHUE", x)
  x <- ifelse(x == "CHAITN", "CHAITEN", x)
  x <- ifelse(x == "SAN FABIN", "SAN FABIAN", x)
  x <- ifelse(x == "ANTRTICA", "ANTARTICA", x)
  x <- ifelse(x == "JUAN FERNNDEZ", "JUAN FERNANDEZ", x)
  x <- ifelse(x == "OLLAGE", "OLLAGUE", x)
  
  return(x)
}

DPA2018$nombrecomuna <- corregir_comuna_dpa(DPA2018$nombrecomuna)




corregir_comuna_danada <- function(x) {
  x <- ifelse(x == "CONCEPCIN", "CONCEPCION", x)
  x <- ifelse(x == "LOS LAMOS", "LOS ALAMOS", x)
  x <- ifelse(x == "HUALPN", "HUALPEN", x)
  x <- ifelse(x == "CAETE", "CANETE", x)
  x <- ifelse(x == "MULCHN", "MULCHEN", x)
  x <- ifelse(x == "LONGAV", "LONGAVI", x)
  x <- ifelse(x == "LOS NGELES", "LOS ANGELES", x)
  x <- ifelse(x == "RO CLARO", "RIO CLARO", x)
  x <- ifelse(x == "SANTA BRBARA", "SANTA BARBARA", x)
  x <- ifelse(x == "PEAFLOR", "PENAFLOR", x)
  x <- ifelse(x == "SAN JOAQUN", "SAN JOAQUIN", x)
  x <- ifelse(x == "ESTACIN CENTRAL", "ESTACION CENTRAL", x)
  x <- ifelse(x == "SAN RAMN", "SAN RAMON", x)
  x <- ifelse(x == "VIA DEL MAR", "VINA DEL MAR", x)
  x <- ifelse(x == "TIRA", "TIRUA", x)
  x <- ifelse(x == "QUILLN", "QUILLON", x)
  x <- ifelse(x == "IQUN", "NIQUEN", x)
  x <- ifelse(x == "VICUA", "VICUNA", x)
  x <- ifelse(x == "COMBARBAL", "COMBARBALA", x)
  x <- ifelse(x == "PUQUELDN", "PUQUELDON", x)
  x <- ifelse(x == "QUELLN", "QUELLON", x)
  x <- ifelse(x == "QUEILN", "QUEILEN", x)
  x <- ifelse(x == "CURACO DE VLEZ", "CURACO DE VELEZ", x)
  x <- ifelse(x == "UOA", "NUNOA", x)
  x <- ifelse(x == "PEALOLN", "PENALOLEN", x)
  x <- ifelse(x == "CONCHAL", "CONCHALI", x)
  x <- ifelse(x == "MFIL", "MAFIL", x)
  x <- ifelse(x == "HUALA", "HUALANE", x)
  x <- ifelse(x == "RNQUIL", "RANQUIL", x)
  x <- ifelse(x == "DOIHUE", "DONIHUE", x)
  x <- ifelse(x == "CURACAUTN", "CURACAUTIN", x)
  x <- ifelse(x == "PUCN", "PUCON", x)
  x <- ifelse(x == "OLMU", "OLMUE", x)
  x <- ifelse(x == "LICANTN", "LICANTEN", x)
  x <- ifelse(x == "CONSTITUCIN", "CONSTITUCION", x)
  x <- ifelse(x == "CAMIA", "CAMINA", x)
  x <- ifelse(x == "MAULLN", "MAULLIN", x)
  x <- ifelse(x == "RO NEGRO", "RIO NEGRO", x)
  x <- ifelse(x == "CHAARAL", "CHANARAL", x)
  x <- ifelse(x == "RO BUENO", "RIO BUENO", x)
  x <- ifelse(x == "COLBN", "COLBUN", x)
  x <- ifelse(x == "PITRUFQUN", "PITRUFQUEN", x)
  x <- ifelse(x == "PURN", "PUREN", x)
  x <- ifelse(x == "VICHUQUN", "VICHUQUEN", x)
  x <- ifelse(x == "CURACAV", "CURACAVI", x)
  x <- ifelse(x == "AISEN", "AISEN", x)
  x <- ifelse(x == "AYSN", "AISEN", x)
  x <- ifelse(x == "SAN JOS DE MAIPO", "SAN JOSE DE MAIPO", x)
  x <- ifelse(x == "TRAIGUN", "TRAIGUEN", x)
  x <- ifelse(x == "VILCN", "VILCUN", x)
  x <- ifelse(x == "TOLTN", "TOLTEN", x)
  x <- ifelse(x == "LA UNIN", "LA UNION", x)
  x <- ifelse(x == "ALHU", "ALHUE", x)
  x <- ifelse(x == "RO HURTADO", "RIO HURTADO", x)
  x <- ifelse(x == "ALTO BO BO", "ALTO BIOBIO", x)
  x <- ifelse(x == "SAN NICOLS", "SAN NICOLAS", x)
  x <- ifelse(x == "RO IBEZ", "RIO IBANEZ", x)
  x <- ifelse(x == "MACHAL", "MACHALI", x)
  x <- ifelse(x == "PUCHUNCAV", "PUCHUNCAVI", x)
  x <- ifelse(x == "COCHAM", "COCHAMO", x)
  x <- ifelse(x == "FUTALEUF", "FUTALEUFU", x)
  x <- ifelse(x == "HUALAIHU", "HUALAIHUE", x)
  x <- ifelse(x == "CHAITN", "CHAITEN", x)
  x <- ifelse(x == "SAN FABIN", "SAN FABIAN", x)
  x <- ifelse(x == "ANTRTICA", "ANTARTICA", x)
  x <- ifelse(x == "AISN", "AISEN", x)
  x <- ifelse(x == "REQUNOA", "REQUINOA", x)
  x <- ifelse(x == "ALTO BIOBO", "ALTO BIOBIO", x)
  
  x <- ifelse(x == "JUAN FERNNDEZ", "JUAN FERNANDEZ", x)
  x <- ifelse(x == "OLLAGE", "OLLAGUE", x)
  return(x)
}





data$COMUNA <- corregir_comuna_danada(data$COMUNA)
DPA2018$nombrecomuna <- corregir_comuna_danada(DPA2018$nombrecomuna)

data_comunas <- unique(data$COMUNA)
dpa_comunas <- unique(DPA2018$nombrecomuna)

comunas_no_en_dpa <- setdiff(data_comunas, dpa_comunas)
comunas_no_en_data <- setdiff(dpa_comunas, data_comunas)

print(comunas_no_en_dpa)
print(comunas_no_en_data)




data <- merge(data, DPA2018[, c("nombrecomuna", "Nombre Regi\x97n desde 2018")], 
            by.x = "COMUNA", by.y = "nombrecomuna", all.x = TRUE)

colnames(data)[colnames(data) == "Nombre Regi\x97n desde 2018"] <- "region"

data$region <- as.character(data$region)

data$region <- ifelse(data$region == "De Ais\x8en del Gral. C. Ib\x87\x96ez del Campo",
                      "De Aisen del Gral. C. Ibanez del Campo", data$region)

data$region <- ifelse(data$region == "De La Araucan\x92a",
                      "De La Araucania", data$region)

data$region <- ifelse(data$region == "De Los R\x92os",
                      "De Los Rios", data$region)

data$region <- ifelse(data$region == "De Magallanes y de La Ant\x87rtica Chilena",
                      "De Magallanes y de La Antartica Chilena", data$region)

data$region <- ifelse(data$region == "De Tarapac\x87",
                      "De Tarapaca", data$region)

data$region <- ifelse(data$region == "De Valpara\x92so",
                      "De Valparaiso", data$region)

data$region <- ifelse(data$region == "De \x84uble",
                      "De Nuble", data$region)

data$region <- ifelse(data$region == "Del B\x92ob\x92o",
                      "Del Biobio", data$region)


data$zona <- with(data, ifelse(region %in% c(
  "De Arica y Parinacota",
  "De Tarapaca",
  "De Antofagasta",
  "De Atacama",
  "De Coquimbo"
), "norte",
ifelse(region %in% c(
  "De Valparaiso",
  "Metropolitana de Santiago",
  "Del Libertador B. O'Higgins",
  "Del Maule",
  "Del Biobio",
  "De Nuble"
), "centro",
ifelse(region %in% c(
  "De La Araucania",
  "De Los Rios",
  "De Los Lagos",
  "De Aisen del Gral. C. Ibanez del Campo",
  "De Magallanes y de La Antartica Chilena"
), "sur",
"ignorada"))))


# Verifica la asignación de zonas
table(data$zona, useNA = "ifany")
table(data$region, data$zona)




cols_diag <- paste0("DIAGNOSTICO", 1:35)

data$cancer <- rowSums(
  substring(as.matrix(data[, cols_diag]), 1, 1) == "C",
  na.rm = TRUE
) > 0

data <- subset(data, cancer == TRUE)

library(readxl)
library(dplyr)


# Base CIE-10 normalizada
cie_base <- CIE_10 %>%
  transmute(
    cod = gsub("\\.", "", toupper(trimws(as.character(`Código`)))),
    codigo_cancer_grupo = substr(cod, 1, 3),
    etiqueta_cancer = as.character(`Descripción`)
  )

# Tabla agrupada: C50, C16, C18, etc.
cie_base_grupo <- cie_base %>%
  group_by(codigo_cancer_grupo) %>%
  summarise(
    etiqueta_cancer = first(etiqueta_cancer),
    .groups = "drop"
  )

# Diagnóstico de cáncer: primer código que empieza con C
data$codigo_cancer <- apply(data[, cols_diag], 1, function(x) {
  x <- gsub("\\.", "", toupper(trimws(as.character(x))))
  cod_c <- x[substring(x, 1, 1) == "C"]
  
  if (length(cod_c) == 0) {
    NA
  } else {
    cod_c[1]
  }
})

# Código agrupado a 3 caracteres
data$codigo_cancer_grupo <- substr(data$codigo_cancer, 1, 3)

# Agregar etiqueta agrupada desde CIE-10
data <- data %>%
  left_join(cie_base_grupo, by = "codigo_cancer_grupo")

# Mantener solo registros con cáncer identificado
data <- data %>%
  filter(!is.na(codigo_cancer_grupo))

# Revisar
table(is.na(data$etiqueta_cancer))
head(data[, c("codigo_cancer", "codigo_cancer_grupo", "etiqueta_cancer")])
# Borrar etiquetas anteriores si existen
data$etiqueta_cancer <- NULL
data$etiqueta_cancer.x <- NULL
data$etiqueta_cancer.y <- NULL

# Crear codigo agrupado
data$codigo_cancer_grupo <- substr(data$codigo_cancer, 1, 3)

# Agregar etiqueta agrupada desde CIE-10
data <- data %>%
  left_join(cie_base_grupo, by = "codigo_cancer_grupo")

names(data)
head(data[, c("codigo_cancer", "codigo_cancer_grupo", "etiqueta_cancer")])



data$region_mapa <- as.character(data$region)

data$RANGO_EDAD <- cut(
  data$EDAD,
  breaks = c(-Inf, 17, 35, 50, Inf),
  labels = c("menor_18", "18_35", "36_50", "51_o_mas"),
  right = TRUE
)


#install.packages("chilemapas")
#install.packages("sf")

library(chilemapas)
library(ggplot2)
library(sf)
library(dplyr)

mapa <- chilemapas::generar_regiones()
names(mapa)
head(mapa)

region_codigos <- data.frame(
  region = c(
    "De Arica y Parinacota",
    "De Tarapaca",
    "De Antofagasta",
    "De Atacama",
    "De Coquimbo",
    "De Valparaiso",
    "Metropolitana de Santiago",
    "Del Libertador B. O'Higgins",
    "Del Maule",
    "De Nuble",
    "Del Biobio",
    "De La Araucania",
    "De Los Rios",
    "De Los Lagos",
    "De Aisen del Gral. C. Ibanez del Campo",
    "De Magallanes y de La Antartica Chilena"
  ),
  codigo_region = c(
    "15", "01", "02", "03", "04",
    "05", "13", "06", "07", "16", "08",
    "09", "14", "10", "11", "12"
  )
)

casos_region_cancer <- data %>%
  filter(!is.na(codigo_cancer_grupo), region != "Ignorada", !is.na(RANGO_EDAD)) %>%
  count(AÑO, SEXO, RANGO_EDAD, region, codigo_cancer_grupo, etiqueta_cancer, name = "casos") %>%
  left_join(region_codigos, by = "region") %>%
  rename(codigo_cancer = codigo_cancer_grupo)

saveRDS(casos_region_cancer, "casos_region_cancer.rds")




