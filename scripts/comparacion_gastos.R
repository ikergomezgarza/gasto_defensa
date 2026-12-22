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
  filter(time>= as.Date("2000-01-01"))


df_total<- df_original |>   filter(cofog99 == "TOTAL",
                                   time %in% as.Date(c("2000-01-01", "2024-01-01")))
  



