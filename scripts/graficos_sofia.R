

#COROPLETAS DE LA UE 2000, 2019, 2024
library(tidyverse)
library(eurostat)
library(rio)
library(sf)
library(giscoR)
library(patchwork)

#COROPLETAS DE LA UE
datos_defensa <- get_eurostat(
  "gov_10a_exp",
  filters = list(
    freq = "A",
    unit = "PC_GDP",
    sector = "S13",
    cofog99 = "GF02",
    na_item = "TE" ))
export(
  datos_defensa,
  "./datos/brutos/gasto_defensa_eurostat.csv")


df_original <- import("datos/brutos/gasto_defensa_eurostat.csv")

#arreglo mis datos 
##2024
df_defensa_pc_pib <- df_original |>
  filter(time == as.Date("2024-01-01"))

df_defensa_mapa <- df_defensa_pc_pib |>
  filter(
    !startsWith(geo, "EU"),
    !startsWith(geo, "EA") )

##2000
df_defensa_pc_pib_2000 <- df_original |>
  filter(time == as.Date("2000-01-01"))

df_defensa_mapa_2000 <- df_defensa_pc_pib_2000 |>
  filter(
    !startsWith(geo, "EU"),
    !startsWith(geo, "EA") )
##2019
df_defensa_pc_pib_2019 <- df_original |>
  filter(time == as.Date("2019-01-01"))

df_defensa_mapa_2019 <- df_defensa_pc_pib_2019 |>
  filter(
    !startsWith(geo, "EU"),
    !startsWith(geo, "EA"))

#Descargo las geometrías del mapa
#5. DESCARGAMOS LAS GEOMETRÍAS DE EUROPA
#Con giscorR
mapa_europa <- gisco_get_countries(year= "2024", 
                                   resolution= "20", 
                                   epsg= "4326") |> 
  filter(EU_STAT== "T")



#6. UNIMOS CON EL MAPA 2024-----------------
mapa_defensa <- mapa_europa |>
  left_join(df_defensa_mapa, by = c("CNTR_ID" = "geo"))

# 2019
mapa_defensa_2019 <- mapa_europa |>
  left_join(df_defensa_mapa_2019, by = c("CNTR_ID" = "geo"))

# 2000
mapa_defensa_2000 <- mapa_europa |>
  left_join(df_defensa_mapa_2000, by = c("CNTR_ID" = "geo"))

#7. HACEMOS MAPAS----------
#2024
mapa_gasto_defensa_2024 <- mapa_defensa |>
  ggplot() +
  geom_sf(aes(fill = values), linewidth = 0.2) +
  labs(title = "Año 2024") +
  coord_sf(
    xlim = c(-25, 45),
    ylim = c(34, 72),
    expand = FALSE
  ) +
  theme_minimal() +
  theme(
    plot.caption = element_text(hjust = 1),
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank()
  )

# MAPA 2019
mapa_gasto_defensa_2019 <- mapa_defensa_2019 |>
  ggplot() +
  geom_sf(aes(fill = values), linewidth = 0.2) +
  labs(title = "Año 2019") +
  coord_sf(
    xlim = c(-25, 45),
    ylim = c(34, 72),
    expand = FALSE
  ) +
  theme_minimal() +
  theme(
    plot.caption = element_text(hjust = 1),
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank()
  )

# MAPA 2000
mapa_gasto_defensa_2000 <- mapa_defensa_2000 |>
  ggplot() +
  geom_sf(aes(fill = values), linewidth = 0.2) +
  labs(title = "Año 2000") +
  coord_sf(
    xlim = c(-25, 45),
    ylim = c(34, 72),
    expand = FALSE
  ) +
  theme_minimal() +
  theme(
    plot.caption = element_text(hjust = 1),
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank()
  )

#8. ESCALA COMÚN
escala_defensa <- function() {
  scale_fill_gradientn(
    colours = c(
      "#DCEAF7",
      "#A6C8E5",
      "#6B9BCB",
      "#08306B"
    ),
    values = c(0, 0.25, 0.45, 1),
    limits = c(0, 4),
    breaks = seq(0, 4, by = 0.5),
    name = "% del PIB",
    oob = scales::squish
  )
}

mapa_gasto_defensa_2000 <-
  mapa_gasto_defensa_2000 +
  escala_defensa()

mapa_gasto_defensa_2019 <-
  mapa_gasto_defensa_2019 +
  escala_defensa()

mapa_gasto_defensa_2024 <-
  mapa_gasto_defensa_2024 +
  escala_defensa()

# SEÑALAMOS PAÍSES

mapa_gasto_defensa_2024 <- mapa_gasto_defensa_2024 +
  annotate("text", x = 31.5, y = 58.7, label = "* EST", colour = "red", size = 2.5) +
  annotate("text", x = 28.6, y = 56.9, label = "* LVA", colour = "red", size = 2.5) +
  annotate("text", x = 28.0, y = 55.2, label = "* LTU", colour = "red", size = 2.5) +
  annotate("text", x = 26.0, y = 52.0, label = "* POL", colour = "red", size = 2.5) +
  annotate("text", x = 28.5, y = 42.7, label = "* BGR", colour = "red", size = 2.5)

#UNIMOS LOS TRES MAPAS
mapas_2000_2019_2024 <- mapa_gasto_defensa_2000 +
  mapa_gasto_defensa_2019 +
  mapa_gasto_defensa_2024 +
  plot_layout(ncol = 3, guides = "collect") &
  theme(
    panel.grid = element_blank(),
    panel.background = element_blank(),
    legend.position = "right"
  )

mapas_2000_2019_2024 <- mapas_2000_2019_2024 +
plot_annotation(
    title = "Evolución del gasto público en defensa en la Unión Europea",
    subtitle = "Gasto en defensa como porcentaje del PIB",
    caption = "Fuente: Elaboración propia a partir de datos de Eurostat (gov_10a_exp)."
  )

mapas_2000_2019_2024


#-------------------------------------------
#DISPERSION GASTOS
datos_defensa_euros <- get_eurostat(
  "gov_10a_exp",
  filters = list(
    freq = "A",
    unit = "MIO_EUR",
    sector = "S13",
    cofog99 = "GF02",
    na_item = "TE" ))

export(
  datos_defensa_euros,
  "datos/brutos/gasto_defensa_milloneseuros.csv")


df_defensa_euros_original <- import(
  "datos/brutos/gasto_defensa_milloneseuros.csv")

df_defensa_pib_original <- import(
  "datos/brutos/gasto_defensa_eurostat.csv")

#GASTO EN DEFENSA EN MILLONES DE EUROS
df_defensa_euros_2024 <- df_defensa_euros_original |>
  filter(time == as.Date("2024-01-01"))

#GASTO EN DEFENSA COMO PORCENTAJE DEL PIB

df_defensa_pib_2024 <- df_defensa_pib_original |>
  filter(time == as.Date("2024-01-01"))


#UNIMOS DATA FRAMES

df_comparacion_defensa <- df_defensa_euros_2024 |>
  select(geo, time, gasto_euros = values) |>
  inner_join(
    df_defensa_pib_2024 |>
      select(geo, time, gasto_pib = values),
    by = c("geo", "time") )

#ELIMINAMOS LOS AGREGADOS

df_comparacion_defensa <- df_comparacion_defensa |>
  filter(
    !startsWith(geo, "EU"),
    !startsWith(geo, "EA")) |>
  arrange(desc(gasto_pib))

#GRÁFICO DISPERSION 2024

paises_destacados <- c(
  "ES", "DE", "FR", "PL", "EE", "IT",
  "IE", "MT", "LV", "CY", "BE")

gr_dispersion_defensa <- df_comparacion_defensa |>
  ggplot(aes(x = gasto_euros, y = gasto_pib)) +
  geom_point(colour = "darkblue", size = 3) +
  labs(
    subtitle = "Año 2024",
    x = "Gasto en defensa (millones de euros)",
    y = "Gasto en defensa (% del PIB)"
  ) +
  theme_minimal() 

gr_dispersion_defensa <- gr_dispersion_defensa +
  geom_point(
    data = df_comparacion_defensa |>
      filter(geo %in% paises_destacados)
  ) +
  geom_text(
    data = df_comparacion_defensa |>
      filter(geo %in% paises_destacados),
    aes(label = geo),
    nudge_y = 0.15 ) +
  scale_x_continuous(
    breaks = seq(0, 60000, by = 5000) ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1) ) +
  scale_y_continuous(
    breaks = seq(0, 4, by = 0.25)) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank())

#EL MISMO GRAFICO PARA 1995

df_defensa_euros_1995 <- df_defensa_euros_original |>
  filter(time == as.Date("1995-01-01"))

df_defensa_pib_1995 <- df_defensa_pib_original |>
  filter(time == as.Date("1995-01-01"))


df_comparacion_defensa_1995 <- df_defensa_euros_1995 |>
  select(geo, time, gasto_euros = values) |>
  inner_join(
    df_defensa_pib_1995 |>
      select(geo, time, gasto_pib = values),
    by = c("geo", "time")
  )


df_comparacion_defensa_1995 <- df_comparacion_defensa_1995 |>
  filter(
    !startsWith(geo, "EU"),
    !startsWith(geo, "EA")
  ) |>
  arrange(desc(gasto_pib))


gr_dispersion_defensa_1995 <- df_comparacion_defensa_1995 |>
  ggplot(aes(x = gasto_euros, y = gasto_pib)) +
  geom_point(colour = "darkblue", size = 3) +
  labs(
    subtitle = "Año 1995",
    x = "Gasto en defensa (millones de euros)",
    y = "Gasto en defensa (% del PIB)"
  ) +
  theme_minimal()


gr_dispersion_defensa_1995 <- gr_dispersion_defensa_1995 +
  geom_point(
    data = df_comparacion_defensa_1995 |>
      filter(geo %in% paises_destacados)
  ) +
  geom_text(
    data = df_comparacion_defensa_1995 |>
      filter(geo %in% paises_destacados),
    aes(label = geo),
    nudge_y = 0.15
  ) +
  scale_x_continuous(
    limits = c(0, 60000),
    breaks = seq(0, 60000, by = 5000)
  ) +
  scale_y_continuous(
    limits = c(0, 4),
    breaks = seq(0, 4, by = 0.25)
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )


#EL MISMO PARA 20219

df_defensa_euros_2019 <- df_defensa_euros_original |>
  filter(time == as.Date("2019-01-01"))

df_defensa_pib_2019 <- df_defensa_pib_original |>
  filter(time == as.Date("2019-01-01"))


df_comparacion_defensa_2019 <- df_defensa_euros_2019 |>
  select(geo, time, gasto_euros = values) |>
  inner_join(
    df_defensa_pib_2019 |>
      select(geo, time, gasto_pib = values),
    by = c("geo", "time")
  )


df_comparacion_defensa_2019 <- df_comparacion_defensa_2019 |>
  filter(
    !startsWith(geo, "EU"),
    !startsWith(geo, "EA")
  ) |>
  arrange(desc(gasto_pib))


gr_dispersion_defensa_2019 <- df_comparacion_defensa_2019 |>
  ggplot(aes(x = gasto_euros, y = gasto_pib)) +
  geom_point(colour = "darkblue", size = 3) +
  labs(
    subtitle = "Año 2019",
    x = "Gasto en defensa (millones de euros)",
    y = "Gasto en defensa (% del PIB)"
  ) +
  theme_minimal()


gr_dispersion_defensa_2019 <- gr_dispersion_defensa_2019 +
  geom_point(
    data = df_comparacion_defensa_2019 |>
      filter(geo %in% paises_destacados)
  ) +
  geom_text(
    data = df_comparacion_defensa_2019 |>
      filter(geo %in% paises_destacados),
    aes(label = geo),
    nudge_y = 0.15
  ) +
  scale_x_continuous(
    limits = c(0, 60000),
    breaks = seq(0, 60000, by = 5000)
  ) +
  scale_y_continuous(
    limits = c(0, 4),
    breaks = seq(0, 4, by = 0.25)
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )
 

#JUNTO LOS TRES GRÁFICOS
gr_dispersion_años <-
  gr_dispersion_defensa_1995 +
  gr_dispersion_defensa_2019 +
  gr_dispersion_defensa + plot_layout(ncol = 3) +
  plot_annotation(
    title = "Gasto en defensa y esfuerzo económico en países europeos")
  




#------------------------------------------
#COMPARACION CON OTROS GASTOS DE LOS PAÍSES DESTACADOS
paises_seleccionados <- c(
  "ES", "EL", "EE", "LV",
  "LT", "PL", "BG", "RO")

datos_gastos_publicos <- get_eurostat(
  "gov_10a_exp",
  filters = list(
    freq = "A",
    unit = "PC_GDP",
    sector = "S13",
    na_item = "TE",
    geo = paises_seleccionados))

export(
  datos_gastos_publicos,
  "datos/brutos/gastos_publicos_eurostat.csv")

df_original <- import("datos/brutos/gastos_publicos_eurostat.csv")

dic_cofog <- get_eurostat_dic("cofog99")
dic_cofog |> filter(str_detect(full_name,
                               regex("health", ignore_case = TRUE))) #GF07


dic_cofog |> filter(str_detect(full_name,
                               regex("education", ignore_case = TRUE))) #GF09



dic_cofog |> filter(str_detect(full_name,
                               regex("defence", ignore_case = TRUE))) #GF02


dic_cofog |> filter(str_detect(full_name,
                               regex("social protection", ignore_case = TRUE))) #GF10

dic_cofog |> filter(str_detect(full_name,
                               regex("economic affairs", ignore_case = TRUE))) #GF04

dic_cofog |> filter(str_detect(full_name,
                               regex("public order", ignore_case = TRUE))) #GF03



df_gastos_filtrados <- df_original |> 
  filter(cofog99 %in% c("GF02", "GF03", "GF04",
                        "GF07", "GF09", "GF10"))

df_gastos_filtrados <- df_gastos_filtrados |>
  mutate(cofog99 = recode(cofog99,
                          "GF02" = "Defensa",
                          "GF03" = "Orden público y seguridad",
                          "GF04" = "Asuntos económicos",
                          "GF07" = "Sanidad",
                          "GF09" = "Educación",
                          "GF10" = "Protección social")) |> 
  filter(time %in% as.Date(c("2000-01-01", "2024-01-01")))



df_total<- df_original |>   filter(cofog99 == "TOTAL",
                                   time %in% as.Date(c("2000-01-01", "2024-01-01")))
#CALCULAR PESO DE CADA PARTIDAS
df_peso_gastos <- df_gastos_filtrados |> 
  left_join(df_total |> 
              select(geo, time, gasto_total= values), 
            by= (c("geo", "time"))) |> 
  mutate(peso= (values/gasto_total)*100)


df_otros <- df_peso_gastos |> 
  group_by(geo, time) |> 
  summarise(peso= 100 - sum(peso), 
            .groups= "drop") |> 
  mutate(cofog99= "Otros gastos")

df_peso_gastos <- bind_rows(
  df_peso_gastos,
  df_otros)

#GRÁFICO 
gr_comparacion_peso <- df_peso_gastos |> 
  mutate(pais= recode(geo, 
                      "BG"= "Bulgaria", 
                      "EE" = "Estonia",
                      "EL" = "Grecia",
                      "ES" = "España",
                      "LT" = "Lituania",
                      "LV" = "Letonia",
                      "PL" = "Polonia",
                      "RO" = "Rumanía")) |> 
  mutate(pais_año= paste(pais, format(time, "%Y"))) |> 
  ggplot(aes(x= pais_año, y=peso, fill=cofog99)) + 
  geom_col(width = 0.7) + 
  scale_fill_manual(values= c("Defensa" = "#264653",
                              "Orden público y seguridad" = "#2A9D8F",
                              "Asuntos económicos" = "#E9C46A",
                              "Sanidad" = "#E76F51",
                              "Educación" = "#457B9D",
                              "Protección social" = "#A8DADC", 
                              "Otros gastos"= "#BDBDBD")) + 
  labs(title= "Composición del gasto público por países", 
       subtitle = "Comparación entre 2000 y 2024", 
       x= "Año", 
       y= "Peso sobre el gasto público total (%)", 
       fill= "Partida de gasto", 
       caption= "Fuente: Elaboración propia a partir de Eurostat (gov_10a_exp).") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    panel.grid.major.x = element_blank(),
    legend.position = "right" ) + 
  geom_vline( xintercept = seq(2.5, 14.5, by=2), 
              colour = "black", 
              linetype= "dashed", 
              linewidth = 0.4) + 
  scale_y_continuous(breaks= seq(0, 100, by=5))


#EVOLUCIÓN DEL GASTO EN DEFENSA

df_original <- import("datos/brutos/gasto_defensa_eurostat.csv")

df_original_nombres <- label_eurostat(df_original, dic = "all")

df_original_nombres <- df_original_nombres |> 
  select(geo, time, values) |> 
  filter(time >= "2010-01-01", time < "2025-01-01") 

df_original_nombres_sin_medias_ue <- df_original_nombres |> 
  filter(geo != "European Union - 27 countries (from 2020)", 
         !startsWith(geo, "Euro area"))   #para hacer el gráfico me va a interesar sin estas medias, teniendo solo los datos del país

#GRÁFICO COMPARACIÓN MEDIA DE LA UE
#MEDIA DE LA UE (2010-2024)

media_ue <- df_original_nombres |> 
  filter(geo== "European Union - 27 countries (from 2020)") |> 
  summarise(media_ue= mean(values, na.rm= TRUE))

#GRÁFICO EVOLUCIÓN DE LOS PAÍSES

gr_evolucion_gasto_defensa <- df_original_nombres_sin_medias_ue |> 
  ggplot(aes(x = time, y = values, colour = geo, group = geo)) + 
  geom_line() +
  geom_hline( yintercept = 1.26,
              colour = "black",
              linewidth = 0.6,
              linetype = "dashed") +
  scale_color_manual(
    values = c(
      "Estonia" = "red",
      "Poland" = "red",
      "Lithuania" = "red",
      "Spain" = "darkblue",
      "Ireland" = "darkgreen",
      "Iceland" = "darkgreen", 
      "Slovakia" = "red", 
      "Hungary"= "red", 
      "Romania"= "red", 
      "Finland"= "red",
      "Latvia"= "red", 
      "Greece" = "darkgreen"),
    na.value = "grey75") +
  labs(title= "Evolución del gasto en defensa agregado (2010-2024)", 
       subtitle= "En comparación con la media anual de la Unión Europea", 
       x= "Año", 
       y= "% del gasto en defensa") + 
  theme_minimal()



paises_destacados <- c("Estonia", "Poland", "Lithuania", 
                       "Slovakia", "Hungary", "Romania", "Finland", 
                       "Latvia", "Spain", "Ireland", "Iceland", "Greece")

gr_evolucion_gasto_defensa<- gr_evolucion_gasto_defensa + geom_text(data = df_original_nombres_sin_medias_ue |> 
                                                                      filter(geo %in% paises_destacados, !is.na(values)) |> 
                                                                      group_by(geo) |> 
                                                                      slice_max(time, n=1),
                                                                    aes(label=geo), 
                                                                    hjust= -0.1, 
                                                                    size= 3) + 
  theme(legend.position = "none") + 
  scale_x_date(expand= expansion(mult= c(0.01, 0.10)))


gr_evolucion_gasto_defensa<- gr_evolucion_gasto_defensa + geom_vline(xintercept= as.Date("2022-01-01"), 
                                                                     colour= "black", 
                                                                     linewidth = 1.2, 
                                                                     linetype= "dashed") + 
  annotate("text", 
           x= as.Date("2022-01-01"), 
           y= Inf, 
           label= "Guerra de Ucrania (2022)", 
           colour= "black",
           hjust= -0.1, 
           vjust= 1.5, 
           size= 3) + 
  annotate("text", 
           x= min(df_original_nombres_sin_medias_ue$time, na.rm= TRUE), 
           y= 1.26, 
           label= "Media UE (1,26%)",
           colour="black", 
           hjust= -0.1, 
           vjust= -1, 
           size= 3) + 
  theme(panel.grid.major= element_blank(), 
        panel.grid.minor= element_blank(), 
        axis.text.x = element_text(angle= 45, hjust= 1))+
  scale_y_continuous ( breaks= seq(0, 3, by= 0.25)) + 
  scale_x_date(date_breaks= "1 year", date_labels = "%Y",
               expand= expansion(mult=c(0.01, 0.10)))












