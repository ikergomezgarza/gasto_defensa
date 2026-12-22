#MAPA GASTO EN DEFENSA POR PAISES DE EUROPA



#1. PAQUETES-----------------------------


library(tidyverse) 
library(eurostat)
library(sf) #geometrías y mapas geográficos
library(giscoR) #acceder a información geográfica

#2. BUSCAR BIEN LOS DATOS --------------------------------------
datos_defensa <- search_eurostat("government expenditure")  #gov_10a_exp

dic_unit <- get_eurostat_dic("unit")
dic_unit |>  filter(str_detect(full_name, "GDP"))   #Queremos términos en porcentaje de PIB, PC_GDP                 


df_original <- get_eurostat("gov_10a_exp",
                            filters = list(time=2024))   #en 2025 no me salian datos de muchos países

#tipo de gasto en defensa
dic_cofog <- get_eurostat_dic("cofog99") #quiero ver como se llama el gasto en defensa


dic_cofog |> filter(str_detect(full_name,  
                               regex("defence", ignore_case = TRUE)))    #usaremos simplemente GF02 (defence), para no duplicar valores y no separar aun en categorias


#3. DESCARGAMOS DIRECTAMENTE EL GASTO EN DEFENSA GLOBAL-----------------------



dic_na_item <- get_eurostat_dic("na_item")

dic_na_item |>
  filter(str_detect(full_name, regex("TE", ignore_case=TRUE )))  #hay una variable que agrega todas las partidas de gasto

#EN EL DATA FRAME NO HAY TOTAL DE GASTO EN DEFENSA, USAMOS TE


#--------------------------------
dic_sector <-  get_eurostat_dic("sector")

dic_sector |>
  filter(str_detect(full_name, regex("general", ignore_case=TRUE )))  #hay una variable que agrega todas las partidas de gasto

df_defensa_pc_pib <- df_original |>
  filter(
    freq == "A",
    unit == "PC_GDP",
    sector == "S13",
    cofog99 == "GF02",
    na_item == "TE")   #TENGO GASTO TOTAL, POR LAS ADMINISTRACIONES PÚBLICAS EN LA FUNCIÓN DE DEFENSA



#4. VOY A ARREGLAR LOS DATOS PARA HACER EL MAPA
df_defensa_mapa <- df_defensa_pc_pib |>
  filter(!startsWith(geo, "EU"), 
         !startsWith(geo, "EA"))

#5. DESCARGAMOS LAS GEOMETRÍAS DE EUROPA
#Con giscorR

mapa_europa <- gisco_get_countries(year= "2024", 
                                   resolution= "20", 
                                   epsg= "4326") |> 
  filter(EU_STAT== "T")


#6. UNIMOS LOS DATOS CON EL MAPA
mapa_defensa  <- mapa_europa |> 
  left_join(df_defensa_mapa, by= c("CNTR_ID" = "geo"))


#7. HACEMOS EL MAPA
##MAPA 2024 -----------------
mapa_gasto_defensa_2024 <- mapa_defensa |> ggplot() + 
  geom_sf(aes(fill= values), linewidth = 0.2)  + 
  labs(title= "Año 2024")+
  coord_sf(xlim = c(-25, 45), 
           ylim= c(34, 72), 
           expand= FALSE) + 
  theme_minimal() + 
  theme(plot.caption= element_text(hjust= 1)) + theme(
     axis.text = element_blank(),
     axis.title = element_blank(),
     axis.ticks = element_blank()  )

#------------------
#8. VOY A HACER LO MISMO PERO PARA EL PRIMER AÑO QUE TENEMOS DATOS Y 2019 ( ANTES DE LA GUERRA EN UCRANIA)

df_original_2019 <- get_eurostat("gov_10a_exp",
                                 filters = list(time=2019))  

df_defensa_pc_pib_2019 <- df_original_2019 |>
  filter(
    freq == "A",
    unit == "PC_GDP",
    sector == "S13",
    cofog99 == "GF02",
    na_item == "TE")  

df_defensa_mapa_2019 <- df_defensa_pc_pib_2019 |>
  filter(!startsWith(geo, "EU"), 
         !startsWith(geo, "EA"))

mapa_defensa_2019  <- mapa_europa |> 
  left_join(df_defensa_mapa_2019, by= c("CNTR_ID" = "geo"))



##MAPA 2019 --------------
mapa_gasto_defensa_2019 <- mapa_defensa_2019|> ggplot() + 
  geom_sf(aes(fill= values), linewidth = 0.2) +
  labs(title= "Año 2019")+
  coord_sf(xlim = c(-25, 45), 
           ylim= c(34, 72), 
           expand= FALSE) + 
  theme_minimal() + 
  theme(plot.caption= element_text(hjust= 1)) + 
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank() )


#---------------2000
df_original_2000 <- get_eurostat("gov_10a_exp",
                                 filters = list(time=2000))  

df_defensa_pc_pib_2000 <- df_original_2000 |>
  filter(
    freq == "A",
    unit == "PC_GDP",
    sector == "S13",
    cofog99 == "GF02",
    na_item == "TE")  

df_defensa_mapa_2000  <- df_defensa_pc_pib_2000  |>
  filter(!startsWith(geo, "EU"), 
         !startsWith(geo, "EA"))

mapa_defensa_2000   <- mapa_europa |> 
  left_join(df_defensa_mapa_2000 , by= c("CNTR_ID" = "geo"))

##MAPA 2000 ---------------
mapa_gasto_defensa_2000  <- mapa_defensa_2000  |> ggplot() + 
  geom_sf(aes(fill= values), linewidth = 0.2)  + 
  labs(title= "Año 2000")+
  coord_sf(xlim = c(-25, 45), 
           ylim= c(34, 72), 
           expand= FALSE)+ 
  theme_minimal() + 
  theme(plot.caption= element_text(hjust= 1)) + 
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank())
#-----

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
    oob = scales::squish )}

mapa_gasto_defensa_2000 <- 
  mapa_gasto_defensa_2000 +
  escala_defensa()

mapa_gasto_defensa_2019 <- 
  mapa_gasto_defensa_2019 +
  escala_defensa()

mapa_gasto_defensa_2024 <- 
  mapa_gasto_defensa_2024 +
  escala_defensa()



library(patchwork)
#QUIERO SEÑALAR UNOS PAÍSES
mapa_gasto_defensa_2024<- mapa_gasto_defensa_2024 +
  annotate("text", x = 31.5, y = 58.7, label = "* EST", colour = "red", size = 2.5) +
  annotate("text", x = 28.6, y = 56.9, label = "* LVA", colour = "red", size = 2.5) +
  annotate("text", x = 28.0, y = 55.2, label = "* LTU", colour = "red", size = 2.5) +
  annotate("text", x = 26.0, y = 52.0, label = "* POL", colour = "red", size = 2.5) +
  annotate("text", x = 28.5, y = 42.7, label = "* BGR", colour = "red", size = 2.5)


mapas_2000_2019_2024<- mapa_gasto_defensa_2000 + mapa_gasto_defensa_2019 + mapa_gasto_defensa_2024 + 
  plot_layout(ncol= 3, guides= "collect") & 
  theme(panel.grid= element_blank(), 
        panel.blackground= element_blank(), 
        legend.position = "right")

mapas_2000_2019_2024<- mapas_2000_2019_2024 + plot_annotation(
  title = "Evolución del gasto público en defensa en la Unión Europea",
  subtitle = "Gasto en defensa como porcentaje del PIB", 
  caption = "Fuente: Elaboración propia a partir de datos de Eurostat (gov_10a_exp).")
  





