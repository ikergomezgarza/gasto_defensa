library(rio)
library(tidyverse) 
library(readxl)
library(gapminder)

# dir.create("./datos")
# dir.create("./datos/procesados")

dir_limpiados <- "./datos/procesados"

Con_cod <- country_codes |> 
  select(Country = country, iso3c = iso_alpha)

# TED ----
# Mismas observaciones con la columna de notice publication number se junta
TED_1 <- import("./datos/brutos/TED_13-12-2026.csv")
TED_2 <- import("./datos/brutos/TED_13-12-2026_2.csv")

TED  <- TED_1 |> 
  rename(Country_buyer = 2,
         Country_seller = 6) |> 
  left_join(TED_2, by= "Notice publication number") |> 
  mutate(same = ifelse(Country_buyer == Country_seller, TRUE, FALSE)) |> 
  mutate(Country_buyer = sub(",.*", "", Country_buyer)) |> 
  mutate(Country_seller = sub(",.*", "", Country_seller)) |> 
  left_join(Con_cod, by= c("Country_buyer" = "Country")) |> 
  rename(iso3c_buyer = iso3c) |> 
  left_join(Con_cod, by= c("Country_seller" = "Country")) |> 
  rename(iso3c_seller = iso3c)

rio::export(TED, paste0(dir_limpiados, "/contratos_ue.csv"))
rm(TED, TED_1, TED_2)

# SIPRI ----
SIPRI <- "datos/brutos/SIPRI-Milex-data-1949-2025_v1.2.xlsx"

## % Gasto Gobierno Mundo ---
df1 <- read_excel(SIPRI, sheet = "Share of Govt. spending", skip = 7) |> 
  drop_na("2025") |> 
  select(-c(2, 3)) |>
  pivot_longer(
    cols = -Country,
    names_to = "year",
    values_to = "Gov_Spending")

## % Gasto per capita Mundo ---
df2 <- read_excel(SIPRI, sheet = "Per capita", skip = 6) |> 
  drop_na("2025") |> 
  select(-2) |>
  pivot_longer(
    cols = -Country,
    names_to = "year",
    values_to = "Per_Capita")

## % Pib mundo ---
df3 <- read_excel(SIPRI, sheet = "Share of GDP", skip = 5) |> 
  drop_na("2025") |> 
  select(-2) |>
  pivot_longer(
    cols = -Country,
    names_to = "year",
    values_to = "Share_GDP")

## $ Millones Doloares mundo ---
df4 <- read_excel(SIPRI, sheet = "Current US$", skip = 5) |> 
  drop_na("2025") |> 
  select(-2)|>
  pivot_longer(
    cols = -Country,
    names_to = "year",
    values_to = "US_Mill")

SIPRI <- df3 |>
  left_join(df2, by = c("Country", "year")) |> 
  left_join(df1, by = c("Country", "year")) |> 
  left_join(df4, by = c("Country", "year")) 

#Ver nombres de paises
Con_cod |> group_by("Country") |> 
  print(n = 187)
SIPRI |> group_by("Country") |> 
  filter(year == "2025") |> 
  select(Country) |> 
  print(n = 187)

SIPRI <- SIPRI |>
  mutate(Country = case_when(
    Country == "Congo, DR" ~ "Congo, Dem. Rep.",
    Country == "Congo, Republic" ~ "Congo, Rep.",
    Country == "Gambia, The" ~ "Gambia",
    Country == "Eswatini" ~ "Swaziland",
    Country == "United States of America" ~ "United States",
    Country == "Korea, North" ~ "Korea, Dem. Rep.",
    Country == "Korea, South" ~ "Korea, Rep.",
    Country == "Czechia" ~ "Czech Republic",
    Country == "Slovakia" ~ "Slovak Republic",
    Country == "Timor Leste" ~ "Timor-Leste",
    Country == "Viet Nam" ~ "Vietnam",
    Country == "Türkiye" ~ "Turkey",
    TRUE ~ Country
  )) |> 
  inner_join(Con_cod, by = "Country")

rio::export(SIPRI, paste0(dir_limpiados, "/datos_mundo.csv"))
rm(df1, df2, df3, df4, SIPRI)

# EUROSTAT ----

poblacion_ue <- import("./datos/brutos/poblacion_ue.csv")
pob_filt <- poblacion_ue |> 
  filter(sex == "T",
         !geo %in% c("EA", "EA12", "EA19", "EA20", "EA21", "EU27_2020", "XK" )) |>
  select(geo, time, poblacion = values)

pib_componentes_ue <- import("./datos/brutos/pib_componentes_ue.csv")
pib_filt <- pib_componentes_ue |> 
  filter(!geo %in% c("EA", "EA12", "EA19", "EA20", "EA21", "EU27_2020", "XK" ),
         unit == "CP_MEUR",
         na_item %in% c("B1GQ", "P3", "P5G", "P6", "P7")) |> 
  mutate(na_item = case_when(
    na_item == "B1GQ" ~ "PIB",
    na_item == "P3" ~ "Consumo",
    na_item == "P5G" ~ "Inversion",
    na_item == "P6" ~ "Exportaciones",
    na_item == "P7" ~ "Importaciones")) |> 
  mutate(iso3c = countrycode::countrycode(
    geo,
      origin = "eurostat",
      destination = "iso3c")) |> 
  left_join(pob_filt, by= c("time", "geo"))

rio::export(pib_filt, paste0(dir_limpiados, "/pib_ue.csv"))

Pib_mill <- pib_filt |> 
  filter(na_item == "PIB") |> 
  select(iso3c, PIB = values, time) 
  

gasto_defensa_ue <- import("./datos/brutos/gasto_defensa_ue.csv")
defensa_filt <- gasto_defensa_ue |> 
  filter(!geo %in% c("EA", "EA12", "EA19", "EA20", "EA21", "EU27_2020", "XK" ),
         unit == "PC_GDP",
         na_item %in% c("TE", "P2", "P3", "P5", "D1", "D4", "D7", "D9")) |> 
  mutate(na_item = case_when(
    na_item == "TE" ~ "Total",
    na_item == "P2" ~ "Funcionamiento",
    na_item == "P3" ~ "Servicios de defensa",
    na_item == "P5" ~ "Inversiones",
    na_item == "D1" ~ "Personal",
    na_item == "D4" ~ "Rentas de la propiedad",
    na_item == "D7" ~ "Transferencias corrientes",
    na_item == "D9" ~ "Transferencia de capital")) |> 
  mutate(iso3c = countrycode::countrycode(
    geo,
    origin = "eurostat",
    destination = "iso3c")) |> 
  left_join(Pib_mill, by= c("iso3c", "time")) |> 
  left_join(pob_filt, by= c("time", "geo"))

rio::export(defensa_filt, paste0(dir_limpiados, "/defensa_ue.csv"))

gasto_publico_ue <- import("./datos/brutos/gasto_publico_ue.csv")
gasto_filt <- gasto_publico_ue |> 
  filter(!geo %in% c("EA", "EA12", "EA19", "EA20", "EA21", "EU27_2020", "XK" ),
         #unit == "PC_GDP",
         cofog99 %in% c("TOTAL", "GF01", "GF02", "GF03", "GF04", "GF05",
                        "GF06", "GF07", "GF08", "GF09", "GF10",
                        "GF0201", "GF0202", "GF0203", "GF0204", "GF0205")) |> 
  mutate(cofog99 = case_when(
    cofog99 == "GF01" ~ "Servicios Publicos",
    cofog99 == "GF02" ~ "Defensa",
    cofog99 == "GF03" ~ "Orden Publico",
    cofog99 == "GF04" ~ "Asuntos Economicos",
    cofog99 == "GF05" ~ "Medio Ambiente",
    cofog99 == "GF06" ~ "Vivienda",
    cofog99 == "GF07" ~ "Salud",
    cofog99 == "GF08" ~ "Cultura",
    cofog99 == "GF09" ~ "Educacion",
    cofog99 == "GF10" ~ "Proteccion Social",
    cofog99 == "GF0201" ~ "Defensa Militar",
    cofog99 == "GF0202" ~ "Defensa Civil",
    cofog99 == "GF0203" ~ "Ayuda Exterior",
    cofog99 == "GF0204" ~ "I+D",
    cofog99 == "GF0205" ~ "Otros",)) |> 
  mutate(iso3c = countrycode::countrycode(
    geo,
    origin = "eurostat",
    destination = "iso3c")) |> 
  left_join(Pib_mill, by= c("iso3c", "time")) |> 
  left_join(pob_filt, by= c("time", "geo"))

rio::export(gasto_filt, paste0(dir_limpiados, "/gasto_ue.csv"))

rm(pib_componentes_ue, poblacion_ue, gasto_defensa_ue, gasto_publico_ue)
rm(Pib_mill, defensa_filt,gasto_filt, pib_filt, pob_filt)


# Ver que medicion uso
unique(pib_componentes_ue$unit)
unique(gasto_defensa_ue$na_item)
unique(gasto_publico_ue$cofog99)



