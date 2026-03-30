# Librerías ----
library(rio)
library(readxl)
library(tidyverse)
library(sf)
library(scales)

# Importamos datos ----

data_idh <- read.csv("idh_clean.csv")
prov_idh <- data_idh %>% #IDH por provincia
  filter(nivel == "PROVINCIA" & anio == 2024) %>% 
  select(nombre, idh)

lenguas_prov <- read.csv("lenguas_prov.csv")

prov_ind <- merge(lenguas_prov, prov_idh, # Merge IDH y lengua materna
                  by.x = "nom_provincia", by.y = "nombre")

res_all <- read.csv("res_all.csv")

ipsos_nc <- import("ipsos_nc.xlsx")
ipsos_nc <- ipsos_nc %>% # Agrupamos y sumamos Blanco/viciado y No precisa
  group_by(eleccion, mes) %>% 
  summarise(sin_cand = sum(porcentaje), .groups = 'drop')


mapa_prov <- st_read("prov/INEI_LIMITE_PROVINCIAL_196_GEOGPSPERU_JUANSUYO_931381206.shp")
mapa_prov$NOMBPROV <- gsub("\u0091", "", mapa_prov$NOMBPROV) # Arreglamos nombres de provincias

data_prov <- merge(mapa_prov, prov_ind, # Unimos índices al mapa
                   by.x = "NOMBPROV", by.y = "nom_provincia")

mapa_dept <- st_read("dept/DEPARTAMENTOS_inei_geogpsperu_suyopomalia.shp")

# 1. Votantes sin candidatos ----

nocand_graph <- ipsos_nc %>% 
  ggplot(
    aes(x = factor(mes, levels = c("Octubre", "Noviembre", "Diciembre", "Enero", "Febrero", "Marzo")),
        y = sin_cand, group = eleccion, colour = eleccion)
  ) +
  geom_line(linewidth = 1.5) +
  geom_point(size = 3) +
  labs(
    title = "Encuestados sin un candidato definido en los meses previos a la elección",
    subtitle = 'Porcentaje de encuestados que responden "Blanco/viciado" o "No precisa"',
    x = "Meses",
    y = "% de encuestados",
    caption = "Fuente: Ipsos (2010, 2011, 2015a, 2015b, 2015c, 2016a, 2016b, 2016c, 2021a, 2021b, 2025a, 2025b, 2026)\nElaboración: Gianfranco Romero (@gfco_rome)"
  ) +
  scale_y_continuous(
    breaks = seq(0,55, by=5),
    limits = c(0,55),
    expand = expansion(add = c(0, 0.1))
  ) +
  scale_colour_discrete(
    name = "Elecciones Generales:",
    labels = c("Elección 2011", "Elección 2016", "Elección 2021", "Elección 2026")
  ) +
  scale_x_discrete(
    expand = expansion(add = c(0.3, 0.3))
  )+
  theme_classic() +
  theme(
    panel.grid.major.y = element_line(colour = "gray", linetype = "dashed"),
    legend.position = "right",
    plot.caption = element_text(hjust = 0)
  )

# Exportamos gráfico en svg
ggsave("nocand_graph.svg", plot = nocand_graph, width = 9, height = 6)

# 2. Votos por 1er y 2do puesto ----

finalist_graph <- res_all %>% 
  filter(puesto %in% c("1_puesto", "2_puesto")) %>% 
  ggplot(
    aes(x = factor(n_eleccion), y = p_votos, fill = puesto)
  ) +
  geom_bar(stat = "identity",
           width = 0.5)  +
  geom_label(
    aes(
      label = paste0(round(p_votos, 1), "%"),
      group = puesto
    ),
    position = position_stack(vjust = 0.5),
    size = 3,
    fill = "white",
    alpha = 0.5
  ) +
  theme_classic() +
  labs(
    title = "Votos obtenidos por el primer y segundo puesto en primera vuelta",
    subtitle = "% de votos obtenidos por cada candidato",
    x = "Año de elección",
    y = "% de votos",
    caption = "Fuente: Infogob (2026)\nElaboración: Gianfranco Romero (@gfco_rome)"
  ) +
  scale_fill_manual(name = "Candidato",
                    values = c("red", "darkgreen"),
                    labels = c("1er puesto", "2do puesto")) +
  scale_y_continuous(
    breaks = seq(0,80, by=5),
    limits = c(0,80),
    expand = expansion(add = c(0, 0.1))
  ) +
  geom_hline(yintercept=50, linetype="longdash", color = "blue", linewidth = 1) +
  theme(
    panel.grid.major.y = element_line(colour = "gray",
                                      linetype = "dashed"))

# Exportamos gráfico en svg
ggsave("finalist_graph.svg", plot = finalist_graph, width = 9, height = 6)

# 3. IDH vs. Lengua originaria ----

## 3.1. IDH ----

breaks_idh <- seq(0.35, 0.80, by = 0.05) # Breaks para IDH

data_prov$idh_cat <- cut(
  data_prov$idh,
  breaks = breaks_idh,
  include.lowest = TRUE,
  right = FALSE
  )

labels_idh <- paste0(
  sprintf("%.2f", breaks_idh[-length(breaks_idh)]),
  " – ",
  sprintf("%.2f", breaks_idh[-1])
  )

levels(data_prov$idh_cat) <- labels_idh

pal_idh <- col_numeric(
  palette = c("red", "yellow", "darkgreen"),
  domain = c(1, length(labels_idh))
  )(1:length(labels_idh))

idh_map <- ggplot(data_prov) +
  geom_sf(
    aes(fill = idh_cat),
    color = "#404040",
    linewidth = 0.2
    ) +
  geom_sf(
    data = mapa_dept,
    fill = NA,
    color = "black",
    linewidth = 0.4
    ) +
  scale_fill_manual(
    values = pal_idh,
    name = "Índice de\nDesarrollo Humano"
    ) +
  guides(
    fill = guide_legend(reverse = TRUE),
    ) +
  labs(
    title = "Índice de Desarrollo Humano por provincia en 2024",
    subtitle = "Provincias con límites departamentales",
    caption = "Fuente: PNUD (2025)\nElaboración: Gianfranco Romero (@gfco_rome)"
    ) +
  theme_void() +
  theme(
    plot.caption = element_text(hjust = 0)
    )

# Exportamos gráfico en svg
ggsave("idh_map.svg", plot = idh_map, width = 6, height = 9)

## 3.2. Lengua originaria como lengua materna ----

breaks_leng <- seq(0, 100, by = 10) # Breaks para Lengua originaria

data_prov$leng_cat <- cut(
  data_prov$Lengua.originaria,
  breaks = breaks_leng,
  include.lowest = TRUE,
  right = FALSE
  )

labels_leng <- paste0(
  sprintf("%.0f", breaks_leng[-length(breaks_leng)]),
  " – ",
  sprintf("%.0f", breaks_leng[-1])
  )

levels(data_prov$leng_cat) <- labels_leng

pal_leng <- col_numeric(
  palette = c("red", "yellow", "darkgreen"),
  domain = c(1, length(labels_leng))
  )(1:length(labels_leng))

leng_map <- ggplot(data_prov) +
  geom_sf(
    aes(fill = leng_cat),
    color = "#404040",
    linewidth = 0.2
    ) +
  geom_sf(
    data = mapa_dept,
    fill = NA,
    color = "black",
    linewidth = 0.4
    ) +
  scale_fill_manual(
    values = pal_leng,
    name = "% de la población"
    ) +
  guides(
    fill = guide_legend(reverse = TRUE)
    ) +
  labs(
    title = "Personas con una lengua originaria como lengua materna por provincia",
    subtitle = "Provincias con límites departamentales",
    caption = "Fuente: INEI (2017)\nElaboración: Gianfranco Romero (@gfco_rome)"
    ) +
  theme_void() +
  theme(
    plot.caption = element_text(hjust = 0)
    )

# Exportamos gráfico en svg
ggsave("leng_map.svg", plot = leng_map, width = 6, height = 9)

























