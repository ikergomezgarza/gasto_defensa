library(dplyr)
library(rio)
library(tidyverse) 
library(eurostat)
library(sf) #geometrías y mapas geográficos
library(giscoR)

# 2000
df_original_2000 <- get_eurostat("gov_10a_exp", filters = list(time = 2000))
write.csv(df_original_2000, "./gasto_defensa_quarto/datos/brutos/gov_a10_exp_2000.csv", row.names = FALSE)

# 2019
df_original_2019 <- get_eurostat("gov_10a_exp", filters = list(time = 2019))
write.csv(df_original_2019, "./gasto_defensa_quarto/datos/brutos/gov_a10_exp_2019.csv", row.names = FALSE)

# 2024
df_original_2024 <- get_eurostat("gov_10a_exp", filters = list(time = 2024))
write.csv(df_original_2024, "./gasto_defensa_quarto/datos/brutos/gov_a10_exp_2024.csv", row.names = FALSE)
