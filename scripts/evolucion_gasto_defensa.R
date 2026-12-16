
#EVOLUCION GASTO DEFENSA EN ESPAÑA

library(tidyverse) 
library(eurostat)

#1. DATA FRAME ORIGINAL

df_original <-  get_eurostat("gov_10a_exp", 
                      filters= list(
                      freq = "A",
                        unit = "PC_GDP",
                       sector = "S13",
                       cofog99 = "GF02",
                      na_item = "TE"))

#2. DATA FRAME LIMPIO 

df_original_nombres <- label_eurostat(df_original, dic = "all")
#2010 es el primer año con datos

df_original_nombres <- df_original_nombres |> 
                        select(geo, time, values) |> 
                        filter(time >= "2010-01-01", time < "2025-01-01") 

df_original_nombres_sin_medias_ue <- df_original_nombres |> 
   filter(geo != "European Union - 27 countries (from 2020)", 
          !startsWith(geo, "Euro area"))   #para hacer el gráfico me va a interesar sin estas medias, teniendo solo los datos del país


#3. GRÁFICO COMPARACIÓN MEDIA DE LA UNIÓN EUROPEA
#3.1 MEDIA UE DESDE 2010 HASTA 2024

media_ue <- df_original_nombres |> 
  filter(geo== "European Union - 27 countries (from 2020)") |> 
  summarise(media_ue= mean(values, na.rm= TRUE))


#3.2 GRAFICO DE LA EVOLUCIÓN DE LOS PAÍSES Y COMPARACIÓN CON LA MEDIA DE TODOS LOS AÑOS DE LA UE


 gr_evolucion_gasto_defensa <- df_original_nombres_sin_medias_ue |> 
   ggplot(aes(x = time, y = values, colour = geo, group = geo)) + 
   geom_line() +
   geom_hline( yintercept = 1.26,
     colour = "red",
     linewidth = 1.2,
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
 
 
 
gr_evolucion_gasto_defensa + geom_text(data = df_original_nombres_sin_medias_ue |> 
                                        filter(geo %in% paises_destacados, !is.na(values)) |> 
                                          group_by(geo) |> 
                                         slice_max(time, n=1),
                                      aes(label=geo), 
                                      hjust= -0.1, 
                                       size= 3) + 
                                      theme(legend.position = "none") + 
                                      scale_x_date(expand= expansion(mult= c(0.01, 0.10)))
                                        




                                    
paises_destacados <- c(
  "Estonia", "Poland", "Lithuania",
  "Spain", "Ireland", "Iceland",
  "Slovakia", "Hungary", "Romania",
  "Finland", "Latvia", "Greece")






#-----------
gr_evolucion_gasto_defensa  + geom_text(
  data = df_original_nombres_sin_medias_ue,
  aes(label = geo),
  hjust = -0.2,
  size = 2.5)   #esto es solo para ver que líeas/países actuaban de una manera más destacada
#---------------
 
 








 
 
