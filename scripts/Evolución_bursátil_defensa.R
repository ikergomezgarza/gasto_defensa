
library(tidyverse)
library(ggtext)
library(scales)
library(ggthemes)
library(ggimage)
library(gganimate)
library(magick)
library(gifski)
library(plotly)


leonardo <- read.csv("datos/brutos/Datos históricos de Leonardo (LDO).csv")
leonardo$empresa <- "Leonardo"
leonardo$pais <- "Italia"



thales <- read.csv("datos/brutos/Datos históricos de Thales (HO).csv")
thales$empresa <- "Thales"
thales$pais <- "Francia"


saab <- read.csv("datos/brutos/Datos históricos de SAAB B (SAABb).csv")
saab$empresa <- "Saab"
saab$pais <- "Suecia"


bae <- read.csv("datos/brutos/Datos históricos de BAE Systems (BAES).csv")
bae$empresa <- "BAE Systems"
bae$pais <- "Reino Unido"


indra <- read.csv("datos/brutos/Datos históricos de Indra (IDR).csv")
indra$empresa <- "Indra"
indra$pais <- "España"


kongsberg <- read.csv("datos/brutos/Datos históricos de Kongsberg (KOG).csv")
kongsberg$empresa <- "Kongsberg"
kongsberg$pais <- "Noruega"



rheinmetall <- read.csv("datos/brutos/Datos históricos de Rheinmetall AG (RHMG).csv")
rheinmetall$empresa <- "Rheinmetall"
rheinmetall$pais <- "Alemania"



EUR_SEK <- read.csv("datos/brutos/Datos históricos EUR_SEK.csv")
EUR_SEK$nombre <- "Tipo de cambio Euro / Corona sueca"

EUR_NOK <- read.csv("datos/brutos/Datos históricos EUR_NOK.csv")
EUR_NOK$nombre <- "Tipo de cambio Euro / Corona Noruega"


EUR_GBP <-  read.csv("datos/brutos/Datos históricos EUR_GBP.csv")
EUR_GBP$nombre <- "Tipo de cambio Euro / Penique de Libra"
mm <- rbind(EUR_SEK,EUR_NOK,EUR_GBP)
ss <- mm |> select(Fecha,Apertura,nombre) |> 
mutate(Fecha = as.Date(Fecha, format = "%d.%m.%Y"))
  
cc <- rbind(bae,indra,kongsberg,leonardo,rheinmetall,saab,thales)

cc <- cc |> mutate(Fecha = as.Date(Fecha, format = "%d.%m.%Y")) |> arrange(pais, empresa, Fecha)

cc <-cc  |> rename(Volumen = Vol., Variación_Diaria =X..var.)
cc <- cc |>  mutate(across(c(Último, Apertura, Máximo, Mínimo), ~ as.numeric(gsub(",", ".", gsub("\\.", "", .)))))

cc<- cc |> 
       group_by(empresa) |> mutate(grupo_precio = ifelse(
                     max(Apertura, na.rm = TRUE) > 500, "Más de 500 €",
                     ifelse(max(Apertura, na.rm = TRUE) > 100, "Entre 100 € y 500 €", "Menos de 100 €"))) |> 
                     mutate(grupo_precio=factor(grupo_precio, levels=c("Más de 500 €", "Entre 100 € y 500 €", "Menos de 100 €")))


cc1 <- left_join(cc,ss,by= "Fecha")
suecia <- cc1 |> filter(pais== "Suecia", nombre=="Tipo de cambio Euro / Corona sueca" )|>
       mutate(Apertura.y = as.numeric(gsub(",", ".", gsub("\\.", "", Apertura.y))),
              Valor_en_euros = Apertura.x / Apertura.y) 
noruega <- cc1 |> filter(pais=="Noruega",nombre=="Tipo de cambio Euro / Corona Noruega") |> 
       mutate(Apertura.y = as.numeric(gsub(",", ".", gsub("\\.", "", Apertura.y))),
              Valor_en_euros= Apertura.x/Apertura.y)
Reino_Unido <- cc1 |> filter(pais== "Reino Unido",nombre=="Tipo de cambio Euro / Penique de Libra") |> 
       mutate(Apertura.y = as.numeric(gsub(",", ".", gsub("\\.", "", Apertura.y))),
         Valor_en_euros = Apertura.x / (Apertura.y * 100))


valores_euros <- rbind(suecia,noruega,Reino_Unido) 
valores_euros <- valores_euros |>  select(Fecha,pais,Valor_en_euros)
data_frame <- left_join(valores_euros,cc1, by=c("Fecha","pais")) 
data_frame_suecia <- data_frame |> filter(pais=="Suecia",nombre== "Tipo de cambio Euro / Corona sueca")
data_frame_noruega <- data_frame |> filter(pais=="Noruega",nombre=="Tipo de cambio Euro / Corona Noruega")
data_frame_Reino_Unido <- data_frame |> filter(pais== "Reino Unido",nombre=="Tipo de cambio Euro / Penique de Libra")
data_frame_si <- rbind(data_frame_noruega,data_frame_suecia, data_frame_Reino_Unido)
cc2 <- cc1 |>
  filter(
    !pais %in% c("Reino Unido", "Suecia", "Noruega"),
    nombre == "Tipo de cambio Euro / Corona sueca")
cc2$Apertura.y <- 1
cc2$nombre <- "Euros"
cc2 <- cc2 |> mutate(valores_euros= Apertura.x) |> select(empresa, pais, nombre, valores_euros, Fecha, grupo_precio,Apertura.y)
data_frame_filtrado <- data_frame_si |>
  ungroup() |>
  select(
    empresa = empresa.x,
    pais,
    nombre,
    valores_euros = Valor_en_euros,
    Fecha,
    grupo_precio,
    Apertura.y
  ) |>
  mutate(Apertura.y = as.numeric(gsub(",", ".", gsub("\\.", "", Apertura.y))))
cc2 <- cc2 |>
  ungroup() |>
  mutate(
    grupo_precio = as.character(grupo_precio),
    Apertura.y   = as.numeric(Apertura.y)
  )

data_frame_filtrado <- data_frame_filtrado |>
  ungroup() |>
  mutate(
    grupo_precio = as.character(grupo_precio),
    Apertura.y   = as.numeric(gsub(",", ".", as.character(Apertura.y)))
  )
df_final <- bind_rows(cc2, data_frame_filtrado) |>
  group_by(empresa) |>
  mutate(
    grupo_precio = ifelse(
      max(valores_euros, na.rm = TRUE) > 200, "Más de 200 €",
      ifelse(max(valores_euros, na.rm = TRUE) > 50, "Entre 50 € y 200 €", "Menos de 50 €")
    ),
    grupo_precio = factor(grupo_precio, levels = c("Más de 200 €", "Entre 50 € y 200 €", "Menos de 50 €"))
  ) |>
  ungroup() |>
  rename(tipo_cambio_euro_moneda = Apertura.y) |>
  select(
    Fecha,
    pais,
    empresa,
    valores_euros,
    tipo_cambio_euro_moneda,
    nombre,
    grupo_precio
  ) 
estallido_guerra_ucrania <- as.Date("2022-02-24")

cc_logos <- df_final |> mutate(
  logo_html = case_when(
    empresa == "Rheinmetall" ~ "<img src='datos/brutos/logos/rheinmetall.png' width='18'/> Rheinmetall",
    empresa == "Indra"       ~ "<img src='datos/brutos/logos/indra.png' width='32'/> Indra",
    empresa == "Thales"      ~ "<img src='datos/brutos/logos/thales.png' width='20'/> Thales",
    empresa == "Leonardo"    ~ "<img src='datos/brutos/logos/leonardo.png' width='9'/> Leonardo",
    empresa == "Kongsberg"   ~ "<img src='datos/brutos/logos/kongsberg.png' width='15'/> Kongsberg",
    empresa == "BAE Systems" ~ "<img src='datos/brutos/logos/bae.png' width='36'/> BAE Systems",
    empresa == "Saab"        ~ "<img src='datos/brutos/logos/saab.png' width='16'/> Saab",
    TRUE                     ~ empresa
  )
)

colores_empresas <- c(
  "<img src='datos/brutos/logos/rheinmetall.png' width='18'/> Rheinmetall" = "#1B365D",
  "<img src='datos/brutos/logos/kongsberg.png' width='15'/> Kongsberg"     = "#0072CE",
  "<img src='datos/brutos/logos/saab.png' width='16'/> Saab"               = "#005293",
  "<img src='datos/brutos/logos/thales.png' width='20'/> Thales"           = "#5C4E9E",
  "<img src='datos/brutos/logos/leonardo.png' width='9'/> Leonardo"       = "#C8102E",
  "<img src='datos/brutos/logos/indra.png' width='32'/> Indra"             = "#008272",
  "<img src='datos/brutos/logos/bae.png' width='36'/> BAE Systems"         = "#D9531E"
)

evolucion_logos <- ggplot(cc_logos, aes(x = Fecha, y = valores_euros, colour = logo_html)) + 
  geom_line(linewidth = 0.9) + 
  facet_wrap(~ grupo_precio, scales = "free_y", ncol = 1) +
  labs(
    x        = NULL,
    y        = "Precio de Apertura (€)", 
    caption  = "Fuente: Investing.com", 
    title    = "Evolución de los Referentes en Defensa Europeos",
    subtitle = "Cotización Mensual en € agrupadas por rango de precio",
    colour   = NULL
  ) +
  scale_color_manual(values = colores_empresas) +
  scale_y_continuous(labels = label_number(suffix = " €")) + 
  geom_vline(xintercept = estallido_guerra_ucrania, linetype = "dashed", color = "grey35", linewidth = 0.6) + 
  annotate(
    "text", 
    x     = as.Date("2022-03-24"), 
    y     = Inf, 
    label = "Guerra de Ucrania",
    size  = 2.5,
    color = "grey30",
    hjust = 0,
    vjust = 2.2
  ) +
  theme_economist() +
  theme(
    plot.title.position = "plot",
    legend.position     = "right",
    legend.text         = element_markdown(size = 9.5, vjust = 0.5),
    plot.title          = element_text(size = 13, face = "bold", hjust = 0, margin = margin(b = 4)),
    plot.subtitle       = element_text(size = 9.5, color = "grey40", hjust = 0, margin = margin(b = 10)),
    plot.caption        = element_text(size = 8, color = "grey50", margin = margin(t = 10)),
    strip.text          = element_text(face = "bold", size = 10, color = "grey20")
  )

evolucion_logos

#Carrera de Barras con las rentabilidades de cada empresa europea, base 100

df_carrera <- cc |> group_by(empresa) |>  mutate(
                         indice_100 = Apertura/first(Apertura) *100 )
df_carrera_ranking <-df_carrera |>  group_by(Fecha) |> mutate (
                         posicion= min_rank(-indice_100)) |> 
                         mutate(mes = format(Fecha, "%Y-%m"))
colores_carrera <- c(
  "Rheinmetall" = "#1B365D",
  "Kongsberg"   = "#0072CE",
  "Saab"        = "#005293",
  "Thales"      = "#5C4E9E",
  "Leonardo"    = "#C8102E",
  "Indra"       = "#008272",
  "BAE Systems" = "#D9531E"
)
p_carrera <- ggplot(df_carrera_ranking, aes (indice_100, y= posicion, fill= empresa,ids= empresa, frame= mes)) + 
            geom_col(orientation= "y",position= "identity" ) +
            geom_text(aes( x = indice_100, label= paste0(" ", empresa, " (", round(indice_100, 0), ")")), 
                      hjust= 0,
                      size= 3.2,
                      color="grey20"
                                        ) + 
             scale_y_reverse(breaks=1:7 ) + 
             scale_fill_manual(values= colores_carrera) + 
  coord_cartesian(xlim = c(0, max(df_carrera$indice_100, na.rm = TRUE) * 1.25)) +
  labs(
    title = "Evolución Acumulada en Defensa Europea (Base 100 = Inicio de la serie)",
    x     = "Índice Base 100",
    y     = "Puesto"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

ggplotly(p_carrera, tooltip = c("empresa", "mes", "indice_100")) |>
  animation_opts(frame = 400, transition = 350, redraw = FALSE)


#Con Magick, logos insertados en barras,
dir.create("datos/limpios/logos_mini", recursive = TRUE, showWarnings = FALSE)

image_read("datos/brutos/logos/rheinmetall.png") |> image_scale("80") |> image_write("datos/limpios/logos_mini/rheinmetall.png")
image_read("datos/brutos/logos/indra.png")       |> image_scale("80") |> image_write("datos/limpios/logos_mini/indra.png")
image_read("datos/brutos/logos/thales.png")      |> image_scale("80") |> image_write("datos/limpios/logos_mini/thales.png")
image_read("datos/brutos/logos/leonardo.png")    |> image_scale("80") |> image_write("datos/limpios/logos_mini/leonardo.png")
image_read("datos/brutos/logos/kongsberg.png")   |> image_scale("80") |> image_write("datos/limpios/logos_mini/kongsberg.png")
image_read("datos/brutos/logos/bae.png")         |> image_scale("80") |> image_write("datos/limpios/logos_mini/bae.png")
image_read("datos/brutos/logos/saab.png")        |> image_scale("80") |> image_write("datos/limpios/logos_mini/saab.png")

# 2. Actualizar las rutas en el case_when
df_carrera_logos <- df_carrera_ranking |>
  mutate(
    empresa = ifelse(empresa == "rheinmetall", "Rheinmetall", empresa),
    logo = case_when(
      empresa == "Rheinmetall" ~ "datos/limpios/logos_mini/rheinmetall.png",
      empresa == "Indra"       ~ "datos/limpios/logos_mini/indra.png",
      empresa == "Thales"      ~ "datos/limpios/logos_mini/thales.png",
      empresa == "Leonardo"    ~ "datos/limpios/logos_mini/leonardo.png",
      empresa == "Kongsberg"   ~ "datos/limpios/logos_mini/kongsberg.png",
      empresa == "BAE Systems" ~ "datos/limpios/logos_mini/bae.png",
      empresa == "Saab"        ~ "datos/limpios/logos_mini/saab.png"
    )
  )

p_logos_anim <- ggplot(df_carrera_logos, aes(x = indice_100, y = posicion, fill = empresa)) +
  geom_col(orientation = "y", width = 0.7) +
  
  geom_image(aes(x = -40, image = logo), size = 0.06, asp = 1.6) +
  geom_text(aes(x = indice_100 + 15, label = paste0(empresa, " (", round(indice_100, 0), ")")),
            hjust = 0, size = 3.5) +
  scale_y_reverse() +
  scale_fill_manual(values = colores_carrera) +
  coord_cartesian(xlim = c(-100, max(df_carrera_logos$indice_100) * 1.25)) +
  theme_minimal() +
  theme(legend.position = "none", axis.text.y = element_blank()) +
  transition_time(Fecha) +
  ease_aes("linear") + 
  labs(title    = "Evolución Acumulada en Defensa Europea (Base 100)" ,
       subtitle = "Mes: {format(frame_time, '%Y-%m')}")

 animate( 
          p_logos_anim,
          nframes  = 84,   
           fps      = 3,
           width    = 750,
            height   = 450,
            
            renderer = gifski_renderer())




