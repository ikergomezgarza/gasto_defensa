library(rio)
library(tidyr)

# dir.create("./datos")
# dir.create("./datos/procesados")

dir_limpiados <- "./datos/procesados"

# Mismas observaciones con la columna de notice publication number se junta
df1 <- import("./datos/brutos/TED_13-12-2026.csv")
df2 <- import("./datos/brutos/TED_13-12-2026_2.csv")
