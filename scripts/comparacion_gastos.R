#COMPARACION CON OTROS GASTOS DE LOS PAÍSES DESTACADOS


paises_seleccionados <- c(
  "ES", "EL", "EE", "LV",
  "LT", "PL", "BG", "RO")


df_original <- get_eurostat("gov_10a_exp",
                            filters = list (
                            freq = "A",
                            unit = "PC_GDP",
                            sector = "S13",
                            na_item = "TE",
                          geo= paises_seleccionados))   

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

#GRÁFICO DEL 2000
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
 


