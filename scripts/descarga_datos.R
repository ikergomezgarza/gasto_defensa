library(dplyr)
library(rio)

# dir.create("./datos")
# dir.create("./datos/brutos")

dir_descargas <- "./datos/brutos"

# Gasto en defensa datos de Eurostat

gasto_defensa_ue <- get_eurostat("gov_10a_exp", filters = list(cofog99 = "GF02"), update_cache = TRUE)
rio::export(gasto_defensa_ue, paste0(dir_descargas, "/gasto_defensa_ue.csv"))

# Datos Economicos datos de Eurostat

filtros <- list( unit    = c("CP_MEUR", "PC_GDP", "CP_MEUR"), freq = "A")
pib_componentes_ue <- get_eurostat("nama_10_gdp", filters = filtros,update_cache = TRUE)
rio::export(pib_componentes_ue, paste0(dir_descargas, "/pib_componentes_ue.csv"))

# Gasto publico

filtros <- list(sector   = "S13", na_item  = "TE", unit     = "PC_GDP", freq     = "A")
gasto_publico_ue <- get_eurostat("gov_10a_exp", filters = filtros, update_cache = TRUE)
rio::export(gasto_publico_ue, paste0(dir_descargas, "/gasto_publico_ue.csv"))

# Poblacion Europea nama_10_pc

filtro = list(age = "TOTAL", freq = "A")
poblacion_ue <- get_eurostat("demo_pjan", filters = filtro, update_cache = TRUE)
rio::export(poblacion_ue, paste0(dir_descargas, "/poblacion_ue.csv"))
