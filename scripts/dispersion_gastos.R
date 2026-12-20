
#LOS PAÍSES QUE MÁS GASTAN EN DEFENSA SON LOS QUE MÁS ESFUERZO ECONÓMICO REALIZAN?
#ESFUERZO MILITAR FRENTE A GASTO ABSOLUTO



#1. GASTO EN DEFENSA EN MILLONES DE EUROS
df_defensa_euros_original <- get_eurostat ("gov_10a_exp", 
                                  filters= list(freq= "A", 
                                                unit= "MIO_EUR", 
                                                sector= "S13", 
                                                cofog99= "GF02", 
                                               na_item= "TE"))
df_defensa_euros_2024 <- df_defensa_euros_original |>
  filter(time == as.Date("2024-01-01"))



#2. GASTO EN DEFENSA COMO PORCENTAJE DEL PIB
df_defensa_pib_original <- get_eurostat(
  "gov_10a_exp",
  filters = list(
    freq = "A",
    unit = "PC_GDP",
    sector = "S13",
    cofog99 = "GF02",
    na_item = "TE"))


df_defensa_pib_2024 <- df_defensa_pib_original |>
  filter(time == as.Date("2024-01-01"))


#3. UNIMOS LOS DF
df_comparacion_defensa <-  df_defensa_euros_2024 |> 
  select(geo, time, gasto_euros= values) |> 
  inner_join(df_defensa_pib_2024 |> 
  select(geo, time, gasto_pib= values), 
  by= c("geo", "time"))

#4. ELIMINO LOS AGREGADOS
df_comparacion_defensa <- df_comparacion_defensa |>
  filter(!startsWith(geo, "EU"), 
         !startsWith(geo, "EA")) |> 
  arrange(desc(gasto_pib))


#5. GRAFICO DE DISPERSION
paises_destacados<- c("ES", "DE", "FR", "PL", "EE", "IT", "IE", "MT", "LV", "CY", "BE")


gr_dispersion_defensa <- df_comparacion_defensa |> 
  ggplot(aes(x=gasto_euros, y= gasto_pib)) +
  geom_point(colour="darkblue", size=3)+ 
  labs(title= "Gasto en defensa y esfuerzo económico en países Europeos", 
       subtitle= "Año 2024", 
       x= "Gasto en defensa (millones de euros)", 
       y= "Gasto en defensa (% del PIB)") + 
  theme_minimal() 


gr_dispersion_defensa<- gr_dispersion_defensa + geom_point( data= df_comparacion_defensa |> 
                                    filter(geo %in% paises_destacados)) + 
  geom_text(data= df_comparacion_defensa |> filter(geo %in% paises_destacados), 
            aes(label= geo, nudge_y= 0.15)) + 
  scale_x_continuous(breaks= seq(0, 60000, by= 5000)) + 
  theme(axis.text.x= element_text(angle=45, hjust=1)) + 
  scale_y_continuous(
    breaks = seq(0, 4, by = 0.25) ) + 
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor= element_blank())



#6. EL MISMO GRÁFICO PERO DEL 1995 (PRIMER AÑO QUE TENEMOS DATOS)
df_defensa_euros_1995 <- df_defensa_euros_original |>
  filter(time == as.Date("1995-01-01"))


df_defensa_pib_1995 <- df_defensa_pib_original |>
  filter(time == as.Date("1995-01-01"))


df_comparacion_defensa_1995 <-  df_defensa_euros_1995 |> 
  select(geo, time, gasto_euros= values) |> 
  inner_join(df_defensa_pib_1995 |> 
               select(geo, time, gasto_pib= values), 
             by= c("geo", "time"))


df_comparacion_defensa_1995 <- df_comparacion_defensa_1995 |>
  filter(!startsWith(geo, "EU"), 
         !startsWith(geo, "EA")) |> 
  arrange(desc(gasto_pib))



gr_dispersion_defensa_1995 <- df_comparacion_defensa_1995 |> 
  ggplot(aes(x=gasto_euros, y= gasto_pib)) +
  geom_point(colour="darkblue", size=3)+ 
  labs(title= "Gasto en defensa y esfuerzo económico en países Europeos", 
       subtitle= "Año 1995", 
       x= "Gasto en defensa (millones de euros)", 
       y= "Gasto en defensa (% del PIB)") + 
  theme_minimal() 


gr_dispersion_defensa_1995 <- gr_dispersion_defensa_1995 + geom_point( data= df_comparacion_defensa_1995 |> 
                                                              filter(geo %in% paises_destacados)) + 
  geom_text(data= df_comparacion_defensa_1995 |> filter(geo %in% paises_destacados), 
            aes(label= geo, nudge_y= 0.15)) + 
  scale_x_continuous(limits=c(0, 60000),
    breaks= seq(0, 60000, by= 5000)) + 
  scale_y_continuous (limits= c(0, 4), 
                      breaks= seq(0, 4, by=0.25))+ 
  theme(axis.text.x= element_text(angle=45, hjust=1)) + 
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor= element_blank())


#7. LO MISMO PARA 2019. ANTES DE LA GUERRA Y ANTES DEL COVID. 
df_defensa_euros_2019 <- df_defensa_euros_original |>
  filter(time == as.Date("2019-01-01"))


df_defensa_pib_2019 <- df_defensa_pib_original |>
  filter(time == as.Date("2019-01-01"))


df_comparacion_defensa_2019 <-  df_defensa_euros_2019 |> 
  select(geo, time, gasto_euros= values) |> 
  inner_join(df_defensa_pib_2019 |> 
               select(geo, time, gasto_pib= values), 
             by= c("geo", "time"))


df_comparacion_defensa_2019 <- df_comparacion_defensa_2019 |>
  filter(!startsWith(geo, "EU"), 
         !startsWith(geo, "EA")) |> 
  arrange(desc(gasto_pib))



gr_dispersion_defensa_2019 <- df_comparacion_defensa_2019 |> 
  ggplot(aes(x=gasto_euros, y= gasto_pib)) +
  geom_point(colour="darkblue", size=3)+ 
  labs(title= "Gasto en defensa y esfuerzo económico en países Europeos", 
       subtitle= "Año 2019", 
       x= "Gasto en defensa (millones de euros)", 
       y= "Gasto en defensa (% del PIB)") + 
  theme_minimal() 


gr_dispersion_defensa_2019 <- gr_dispersion_defensa_2019 + geom_point( data= df_comparacion_defensa_2019 |> 
                                                                         filter(geo %in% paises_destacados)) + 
  geom_text(data= df_comparacion_defensa_2019 |> filter(geo %in% paises_destacados), 
            aes(label= geo, nudge_y= 0.15)) + 
  scale_x_continuous(limits=c(0, 60000),
                     breaks= seq(0, 60000, by= 5000)) + 
  scale_y_continuous (limits= c(0, 4), 
                      breaks= seq(0, 4, by=0.25))+ 
  theme(axis.text.x= element_text(angle=45, hjust=1)) + 
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor= element_blank())

#8. LOS TRES GRÁFICOS JUNTOS
gr_dispersion_años<- gr_dispersion_defensa_1995 + gr_dispersion_defensa_2019 + gr_dispersion_defensa



#9. VARIACION PORCENTUAL. UNIMOS DATOS 1995-2024
library(gt)

df_variacion_defensa<- df_comparacion_defensa_1995 |> 
  select(geo, gasto_pib_1995= gasto_pib) |> 
  inner_join(df_comparacion_defensa |> 
               select(geo, gasto_pib_2024 = gasto_pib), by="geo")


df_variacion_defensa <- df_variacion_defensa |> 
  mutate(variacion_pp= gasto_pib_2024 - gasto_pib_1995, 
         variacion_pct= ((variacion_pp)/gasto_pib_1995)*100)

tabla_variacion_min <- df_variacion_defensa |> 
  arrange(variacion_pct) |> 
  slice_head(n=5) |> 
  gt() |> 
  tab_header(title= "Evolución del gasto en defensa", 
             subtitle= "Comparación entre 1995 y 2024") |> 
  cols_label (geo= "País", 
              gasto_pib_1995= "1995 (% PIB)", 
              gasto_pib_2024= "2024 (% PIB)", 
              variacion_pp= "Variación (p.p)", 
              variacion_pct= "Variación (%)")
  

tabla_variacion_max <- df_variacion_defensa |> 
  arrange(desc(variacion_pct)) |> 
  slice_head(n=5) |> 
  gt() |> 
  tab_header(title= "Evolución del gasto en defensa", 
             subtitle= "Comparación entre 1995 y 2024") |> 
  cols_label (geo= "País", 
              gasto_pib_1995= "1995 (% PIB)", 
              gasto_pib_2024= "2024 (% PIB)", 
              variacion_pp= "Variación (p.p)", 
              variacion_pct= "Variación (%)")


