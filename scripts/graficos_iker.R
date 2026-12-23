library(tidyverse)
library(gganimate) #install.packages("gganimate")
library(rio)
library(scales)
library(countrycode)
library(ggimage) #install.packages("ggimage")
library(networkD3)
library(patchwork)
library(sf) 
library(htmlwidgets)
library(plotly)
library(tmlwidgets)


# Race to win ----
datos_mundo <- import("./datos/procesados/datos_mundo.csv")

datos_rank <- datos_mundo |>
  select(Country, year, US_Mill, iso3c) |>
  mutate(year = as.integer(year),
         US_Mill = as.numeric(US_Mill)) |>
  mutate(iso2 = countrycode(iso3c, origin = "iso3c", destination = "iso2c")) |> 
  filter(!is.na(US_Mill)) |>
  group_by(year) |>
  mutate(rank = rank(-US_Mill, ties.method = "first")) |>
  mutate(etiqueta = factor(format(round(US_Mill), big.mark = ",", trim = TRUE))) |> 
  filter(rank <= 10) |>
  ungroup()

# 2. Gráfico
p <- ggplot(datos_rank, aes(x = rank, y = US_Mill, group = Country, fill = US_Mill)) +
  geom_col(width = 0.9) +
  geom_flag(aes(y = -40000, image = iso2), size = 0.07) +
  geom_text(aes(label = etiqueta), hjust = -0.1) +
  scale_fill_gradient(low = "#DCEAF7",
                      high = "#08306B",
                      limits = c(0, 300000),
                      oob = scales::squish,
                      name = "Millones de US$",
                      labels = scales::comma,
                      na.value = "grey85") +
  coord_flip(clip = "off") +
  scale_x_reverse() +
  labs(title = "Año: {closest_state}", x = NULL, y = "Millones de US$") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none",
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        plot.margin = margin(10, 80, 10, 100)) +
  transition_states(year, transition_length = 4, state_length = 1) +
  ease_aes("cubic-in-out")

# 3. Renderizar y guardar
animate(p, nframes = 300, fps = 20, width = 900, height = 550,
        renderer = gifski_renderer())
anim_save("race_contry.gif", path = "./plots/" )



# Sankey ES ----

gasto_publico <- import("./datos/procesados/gasto_ue.csv")
gasto_defensa <- import("./datos/procesados/defensa_ue.csv")


nivel_1 <- c("Servicios Publicos", "Defensa", "Orden Publico", "Asuntos Economicos",
             "Medio Ambiente", "Vivienda", "Salud", "Cultura", "Educacion",
             "Proteccion Social")

nivel_2 <- c("Funcionamiento","Servicios de defensa", "Inversiones")

nivel_3 <- c("Personal", "Rentas de la propiedad", "Transferencias corrientes", "Transferencia de capital")

gasto_1 <- gasto_publico |> 
  filter(geo == "ES" & time == "2024-01-01" & cofog99 %in% nivel_1) |> 
  mutate(PC_total = values / (sum(values)) * 100)

gasto_2 <- gasto_defensa |> 
  filter(geo == "ES" & time == "2024-01-01" & na_item %in% nivel_2 & sector == "S13") |> 
  mutate(PC_total = values / (sum(values)))

gasto_3 <- gasto_defensa |> 
  filter(geo == "ES" & time == "2024-01-01" & na_item %in% nivel_3 & sector == "S13") |> 
  mutate(values = values + .1) |> 
  mutate(PC_total =  (values / (sum(values))))

link_1 <- data.frame(source = "Gasto público",
                     target = gasto_1$cofog99,
                     value  = gasto_1$PC_total)

link_2 <- data.frame(source = "Defensa",
                     target = gasto_2$na_item,
                     value  = gasto_2$PC_total)

link_3 <- data.frame(source = "Servicios de defensa",
                     target = gasto_3$na_item,
                     value  = gasto_3$PC_total)

links <- bind_rows(link_1, link_2, link_3)

links_es <- links |> 
  rename(value_es = value)

nodes <- data.frame(
  name = c("Gasto público",
           nivel_1[nivel_1 %in% gasto_1$cofog99],
           nivel_2[nivel_2 %in% gasto_2$na_item],
           nivel_3[nivel_3 %in% gasto_3$na_item]))

links$IDsource <- match(links$source, nodes$name)-1
links$IDtarget <- match(links$target, nodes$name)-1

colores <- htmlwidgets::JS('d3.scaleOrdinal()
  .range(["#08306B", "#08519C", "#2171B5", "#4292C6", "#6BAED6", "#9ECAE1"])')

p_es <- sankeyNetwork (Links = links, Nodes = nodes,
                       Source = "IDsource", Target = "IDtarget",
                       Value = "value", NodeID = "name", 
                       colourScale = colores,
                       sinksRight=FALSE)
p_es
links
nodes


# Sankey EU ----

gasto_1 <- gasto_publico |> 
  filter(time == "2024-01-01" & cofog99 %in% nivel_1) |> 
  group_by(geo) |> 
  mutate(PC_total = values / sum(values) * 100) |> 
  ungroup() |> 
  group_by(cofog99) |> 
  summarise(PC_total = mean(PC_total, na.rm = TRUE))


gasto_2 <- gasto_defensa |> 
  filter(time == "2024-01-01" & na_item %in% nivel_2 & sector == "S13") |> 
  group_by(geo) |> 
  mutate(PC_total = values / sum(values)) |> 
  ungroup() |> 
  group_by(na_item) |> 
  summarise(PC_total = mean(PC_total, na.rm = TRUE))


gasto_3 <- gasto_defensa |> 
  filter(time == "2024-01-01" & na_item %in% nivel_3 & sector == "S13") |> 
  mutate(values = values + .1) |> 
  group_by(geo) |> 
  mutate(PC_total = values / sum(values)) |> 
  ungroup() |> 
  group_by(na_item) |> 
  summarise(PC_total = mean(PC_total, na.rm = TRUE))

link_1 <- data.frame(source = "Gasto público",
                     target = gasto_1$cofog99,
                     value  = gasto_1$PC_total)

link_2 <- data.frame(source = "Defensa",
                     target = gasto_2$na_item,
                     value  = gasto_2$PC_total)

link_3 <- data.frame(source = "Servicios de defensa",
                     target = gasto_3$na_item,
                     value  = gasto_3$PC_total)

links <- bind_rows(link_1, link_2, link_3)

links_eu <- links |> 
  rename(value_eu = value)

nodes <- data.frame(
  name = c("Gasto público",
           nivel_1[nivel_1 %in% gasto_1$cofog99],
           nivel_2[nivel_2 %in% gasto_2$na_item],
           nivel_3[nivel_3 %in% gasto_3$na_item]))
           
links$IDsource <- match(links$source, nodes$name)-1
links$IDtarget <- match(links$target, nodes$name)-1

colores <- htmlwidgets::JS('d3.scaleOrdinal()
  .range(["#08306B", "#08519C", "#2171B5", "#4292C6", "#6BAED6", "#9ECAE1"])')

p_eu <- sankeyNetwork(Links = links, Nodes = nodes,
              Source = "IDsource", Target = "IDtarget",
              Value = "value", NodeID = "name", 
              colourScale = colores,
              sinksRight=FALSE)

p_es 
p_eu


#Diferencia EU y España

links <- links_es |> 
  left_join(links_eu, by = c("source", "target")) |> 
  mutate(color = ifelse(value_es < value_eu, "Menos", "Mas"))

links$IDsource <- match(links$source, nodes$name)-1
links$IDtarget <- match(links$target, nodes$name)-1

# cada nodo toma el color de la rama que le llega
nodes$group <- links$color[match(nodes$name, links$target)]
nodes$group[is.na(nodes$group)] <- "Neutro" 

colores <- htmlwidgets::JS('d3.scaleOrdinal()
  .domain(["Menos", "Mas", "Neutro"])
  .range(["#FF0000", "#08519C", "#999999"])')

p_es_dif <- sankeyNetwork(Links = links, Nodes = nodes,
                          Source = "IDsource", Target = "IDtarget",
                          Value = "value_es", NodeID = "name",
                          NodeGroup = "group",
                          LinkGroup = "color",
                          colourScale = colores,
                          sinksRight = FALSE)
p_es_dif

saveWidget(p_es_dif, "./plots/sankey_dif_es.html", selfcontained = TRUE)


# saveWidget(p, file=paste0( getwd(), "/HtmlWidget/sankeyBasic1.html"))
saveWidget(p_es, "./plots/desgloce_gasto_es.html")
saveWidget(p_eu, "./plots/desgloce_gasto_eu.html")
rm(list = ls())

# Mundo Gasto defensa ----

datos_mundo <- import("./datos/procesados/datos_mundo.csv")
geo_mundo <- rnaturalearth::ne_countries() |>
  select(adm0_a3)

datos <- datos_mundo |>
  mutate(year = as.integer(year)) |>
  filter(year == 2025) |>
  mutate(US_Mill = as.numeric(US_Mill)) |>
  filter(!is.na(US_Mill)) |>
  select(iso3c, US_Mill, Country)

df <- geo_mundo |>
  left_join(datos, by = c("adm0_a3" = "iso3c")) 


mapa_interactivo_gasto <- plot_ly(type = "choropleth", 
                                  locations = df$Country,
                                  locationmode = "country names",
                                  z = df$US_Mill,
                                  colorscale = list(c(0, "#DCEAF7"),   
                                                    c(1, "#08306B")),  
                                  zmin = 0,                            
                                  zmax = 300000) |>
  colorbar(title = "Millones de US$", tickformat = ",", x = 0.5, xanchor = "center",
           y = -0.05, len = 0.6, thickness = 12) |> 
  layout(title = "Gasto militar en el mundo<br><sup>Millones de dólares corrientes. Año 2025</sup>",
         margin = list(l = 0, r = 0, t = 50, b = 0),
         annotations = list(text = "Fuente: SIPRI",
                            x = 1, y = -0.08,
                            xref = "paper", yref = "paper",
                            showarrow = FALSE))

mapa_interactivo_gasto

ggsave("./plots/mapa_gasto_dolares.png", mapa_interactivo_gasto, width = 10, height = 6, bg = "white")



# Mundo % gasto ----
datos <- datos_mundo |>
  mutate(year = as.integer(year)) |>
  filter(year == 2025) |>
  mutate(Share_GDP = round(as.numeric(Share_GDP) * 100,1)) |>
  filter(!is.na(Share_GDP)) |>
  select(iso3c, Share_GDP, Country)

df_pib <- geo_mundo |>
  left_join(datos, by = c("adm0_a3" = "iso3c"))

mapa_interactivo_PC_PIB <- plot_ly(type = "choropleth", 
                                   locations = df_pib$Country,
                                   locationmode = "country names",
                                   z = df_pib$Share_GDP,
                                   colorscale = list(c(0, "#DCEAF7"),   
                                                     c(1, "#08306B")),  
                                   zmin = 0,                            
                                   zmax = 20) |>
  colorbar(title = "Gasto % PIB", tickformat = ",", x = 0.5, xanchor = "center",
           y = -0.05, len = 0.6, thickness = 12) |>  
  layout(title = "Gasto militar en el mundo<br><sup>Porcentaje de PIB. Año 2025</sup>",
         margin = list(l = 0, r = 0, t = 50, b = 0),
         annotations = list(text = "Fuente: SIPRI",
                            x = 1, y = -0.08,
                            xref = "paper", yref = "paper",
                            showarrow = FALSE))

mapa_interactivo_PC_PIB
ggsave("./plots/mapa_gasto_PC_PIB.png", mapa_interactivo_PC_PIB, width = 10, height = 6, bg = "white")




# Mundo animado % gasto ----
datos_mundo <- import("./datos/procesados/datos_mundo.csv")
geo_mundo <- rnaturalearth::ne_countries() |>
  select(adm0_a3)

datos <- datos_mundo |>
  mutate(year = as.integer(year)) |>
  mutate(Share_GDP = (as.numeric(Share_GDP)) * 100) |>
  select(iso3c, Share_GDP, year)

df_pib <- geo_mundo |>
  left_join(datos, by = c("adm0_a3" = "iso3c"))

p <- df_pib |> ggplot() + 
  geom_sf(aes(fill = Share_GDP), linewidth = 0.2) + 
  scale_fill_gradient(low = "#DCEAF7", 
                      high = "#08306B", 
                      name = "% del PIB",
                      limits = c(0, 25),
                      na.value = "grey85") + 
  labs(title = "Año: {closest_state}", x = NULL, y = NULL,
       subtitle = "Porcentaje del PIB", 
       caption = "Fuente: SIPRI") +
  theme_minimal() + 
  theme(plot.caption = element_text(hjust = 1)) + 
  transition_states(year, transition_length = 4, state_length = 1) +
  ease_aes("cubic-in-out")

animate(p, nframes = 300, fps = 20, width = 900, height = 550,
        renderer = gifski_renderer())

anim_save("evolucion_paises.gif", path = "./plots/" )

mapa_gasto_PIB_2025
ggsave("./plots/mapa_gasto_PC_PIB.png", mapa_gasto_PIB_2025, width = 10, height = 6, bg = "white")
quartz()   # en Mac
print(mapa_gasto_PIB_2025)


# Contratos UE ----

contratos_ue <- import("./datos/procesados/contratos_ue.csv") 

contratos <- contratos_ue |> 
  mutate(anyo = as.integer(str_extract(`Notice publication number`, "\\d{4}(?=\\D*$)")),  
         tipo = str_trim(str_extract(`Main nature of the contract`, "^[^,]+")),
         actividad = str_trim(str_extract(`Activity of the contracting authority`, "^[^,]+")),
         diferencia = `Estimated value excluding VAT` - `Value of the tender`,
         porcentaje = (`Estimated value excluding VAT` - `Value of the tender`) / `Estimated value excluding VAT`) |> 
  drop_na(tipo, `Estimated value excluding VAT`, `Value of the tender`) |> 
  distinct(across(-c(`Publication date`,`Notice publication number`, `Value of the tender`, diferencia)), .keep_all = TRUE) |> 
  filter(anyo >= 2024, diferencia < 1000000000, `Estimated value excluding VAT` > 1000) 
  
contratos_anuales <- contratos |> 
  summarise(n = n(), .by = c(anyo, tipo))

p1 <- contratos_anuales |> 
  ggplot(aes(anyo, n, color = tipo, group = tipo)) + 
  geom_line(linewidth = 1) +
  labs(title = "Evolución anual de los contratos",
       x = NULL,
       y = "Número de contratos") +
  scale_color_viridis_d() +
  theme_minimal() 
p1

contratos_anuales <- contratos |> 
  summarise(n = n(), .by = c(anyo, tipo))

p1 <- contratos_anuales |> 
  ggplot(aes(anyo, n, color = tipo, group = tipo)) + 
  geom_line(linewidth = 1) +
  labs(title = "Evolución anual de los contratos",
       x = NULL,
       y = "Número de contratos") +
  scale_color_viridis_d() +
  theme_minimal() 
p1


contratos_diferencia <-  contratos |> 
  summarise(media = mean(diferencia, na.rm = TRUE), .by = tipo)

p2.1 <- contratos_diferencia |> 
  ggplot(aes(tipo, -media, fill = tipo)) + 
  geom_col(width = 0.6) +
  labs(title = "Diferencia media por tipo de contrato",
       x = NULL,
       y = "Diferencia media") +
  scale_y_continuous(labels = scales::label_number(big.mark = ",")) +
  scale_fill_viridis_d() +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

contratos_porcentaje <-  contratos |> 
  summarise(media = mean(porcentaje, na.rm = TRUE), .by = tipo)

p2.2 <- contratos_porcentaje |> 
  ggplot(aes(tipo, -media, fill = tipo)) + 
  geom_col(width = 0.6) +
  labs(title = "Diferencia porcentual por tipo de contrato",
       x = NULL,
       y = "Diferencia porcentual") +
  scale_y_continuous(labels = scales::label_number(big.mark = ",")) +
  scale_fill_viridis_d() +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p2.1 + p2.2
  

p3 <- contratos_anuales |> 
  summarise(n = sum(n), .by = actividad) |> 
  ggplot(aes(x = "", y = n, fill = actividad)) +
  geom_col(width = 1, color = "white") +
  coord_polar("y") +
  labs(title = "Distribución de contratos por actividad",
       x = NULL, y = NULL, fill = NULL) +
  scale_fill_viridis_d() +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "right"
  )

p3

contratos_diferencia <-  contratos |> 
  summarise(media = mean(diferencia, na.rm = TRUE), .by = actividad) |> 
  filter(abs(media) > 500000)

contratos_diferencia <-  contratos |> 
  summarise(media = mean(diferencia, na.rm = TRUE), .by = actividad) |> 
  filter(abs(media) > 500000)

p4.1 <- contratos_diferencia |> 
  ggplot(aes(actividad, -media, fill = actividad)) + 
  geom_col(width = 0.6) +
  labs(title = "Diferencia media por actividad de contrato",
       x = NULL,
       y = "Diferencia media") +
  scale_y_continuous(labels = scales::label_number(big.mark = ",")) +
  scale_fill_viridis_d() +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

contratos_porcentaje <-  contratos |> 
  summarise(media = mean(porcentaje, na.rm = TRUE), .by = actividad) |> 
  filter(actividad %in% c("Airport-related activities", "Defence", "Economic affairs", "Health", "Public order and safety"))

p4.2 <- contratos_porcentaje |> 
  ggplot(aes(actividad, -media, fill = actividad)) + 
  geom_col(width = 0.6) +
  labs(title = "Diferencia porcentual por actividad de gobierno",
       x = NULL,
       y = "Diferencia porcentual") +
  scale_y_continuous(labels = scales::label_number(big.mark = ",")) +
  scale_fill_viridis_d() +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p4.1 / p4.2


