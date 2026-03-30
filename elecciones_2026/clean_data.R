# Librerías ----
library(rio)
library(readxl)
library(tidyverse)

# Índice de Desarrollo Humano ----

raw_idh <- read_excel(
  "anexo_1-idh_2017-2024_a_nivel_distrital.xlsx", # Importamos data
  col_names = FALSE
  )

fila_anio <- raw_idh[1, ] # Años
fila_ind <- raw_idh[2, ] # Indicadores

for (i in seq_along(fila_anio)) { # Rellenar años
  if (is.na(fila_anio[i]) && i > 1) {
    fila_anio[i] <- fila_anio[i - 1]
  }
}

nombres <- character(ncol(raw_idh))

for (i in seq_len(ncol(raw_idh))) {
  ind <- as.character(fila_ind[[i]])
  anio <- as.character(fila_anio[[i]])
  
  if (is.na(ind) & is.na(anio)) {
    nombres[i] <- NA
  } else if (!is.na(ind) & is.na(anio)) {
    nombres[i] <- ind
  } else {
    nombres[i] <- paste(ind, anio, sep = "_")
  }
}

df <- raw_idh %>%
  slice(-(1:5)) %>%
  setNames(nombres)

df <- df %>%
  rename(
    Ubigeo = 1,
    Nombre = 2
  )

df <- df %>% # Establecemos los niveles
  mutate(
    Nivel = case_when(
      Ubigeo == "000000" ~ "PAIS",
      str_sub(Ubigeo, 3, 6) == "0000" ~ "DEPARTAMENTO",
      str_sub(Ubigeo, 5, 6) == "00" ~ "PROVINCIA",
      TRUE ~ "DISTRITO"
    )
  )

cols_anio <- df %>%
  select(matches("_[0-9]{4}$")) %>%
  colnames()

df_long <- df %>% # Separamos por año
  pivot_longer(
    cols = all_of(cols_anio),
    names_to = c("Indicador", "Año"),
    names_sep = "_",
    values_to = "Valor"
  ) %>%
  mutate(
    Año = as.integer(Año),
    Valor = as.numeric(Valor)
  )

df_final <- df_long %>% # Aplicamos pivot_longer
  pivot_wider(
    names_from = Indicador,
    values_from = Valor
  )


df_final <- df_final %>% # Establecemos nombres de columnas
  rename(
    poblacion = Población,
    esp_vida = `Esperanza de Vida al Nacer`,
    anios_edu = `Años de educación`,
    irpc_hog = `Ingreso real per cápita del hogar`,
    ve_anios_edu = `Valor esperado de años de educación en el hogar`,
    anio = Año,
    ubigeo = Ubigeo,
    nombre = Nombre,
    nivel = Nivel,
    idh = IDH,
    ranking_dist = Ranking
  )

# Exportamos los datos
write.csv(df_final, "idh_clean.csv", row.names = FALSE)

# Lengua Originaria como Lengua Materna ----

#Importamos datos
idiom_raw <- readxl::read_xlsx("reporte.xlsx")

idiom_raw <- idiom_raw[2:3] # Eliminamos columnas irrelevantes

colnames(idiom_raw) <- c("idioma", "n_casos") # Asignamos nombres a columnas

idiom_raw <- idiom_raw %>% # Eliminamos NA
  filter(!is.na(idioma))

idiom_raw <- idiom_raw %>% # Quitamos la sección de Resumen
  slice(-c(which(idioma == "RESUMEN"):n()))

# Establecemos la columna de provincias
idiom_long <- idiom_raw %>%
  mutate(
    provincia = if_else(
      str_detect(idioma, "AREA"),
      n_casos,
      NA_character_
    )
  ) %>%
  fill(provincia, .direction = "down") %>% 
  filter(!str_detect(idioma, "AREA")) %>% 
  mutate(n_casos = as.numeric(n_casos)) %>% 
  drop_na()

idiom_long <- idiom_long %>% 
  filter(!str_detect(idioma, "No Aplica"))

idiom_long <- idiom_long %>% # Nos quedamos solo con el nombre de la provincia
  mutate(
    nom_provincia = case_when( # Callao y provincias de Madre de Dios están codificadas diferente
      str_detect(provincia, "Madre de Dios") ~ str_split_i(provincia, "prov. de ", i = 2),
      str_detect(provincia, "Callao") ~ str_split_i(provincia, "del ", i = 2),
      TRUE ~ str_split_i(provincia, ": ", i = 2)
    )
  ) %>% 
  select(-provincia)

idiom_long <- idiom_long %>% #Quitamos el Total de cada provincia
  filter(idioma != "Total")

idiom_long <- idiom_long %>% # Agrupamos lenguas originarias y otras lenguas
  mutate(
    tipo_lengua = case_when(
      idioma %in% c("Portugués", "Otra lengua extranjera", "Lengua de señas peruanas", "No escucha, ni habla",
                    "No sabe / No responde") ~ "Otros",
      idioma == "Castellano" ~ "Español",
      TRUE ~ "Lengua originaria"
    )
  )

idiom_long <- idiom_long %>%
  group_by(nom_provincia, tipo_lengua) %>%
  summarise(
    sum_leng = sum(n_casos, na.rm = TRUE),
    .groups = "drop"
  )

idiom_long <- idiom_long %>%
  group_by(nom_provincia, tipo_lengua) %>%
  summarise(
    total_idiom = sum(sum_leng, na.rm = TRUE),
    .groups = "drop_last"
  ) %>%
  mutate(
    total_prov = sum(total_idiom),
    porcentaje = 100 * total_idiom / total_prov
  ) %>%
  ungroup() %>% 
  select(-c(total_idiom, total_prov))


idiom_wide <- idiom_long %>% 
  pivot_wider(names_from = tipo_lengua, values_from = porcentaje)

idiom_wide <- idiom_wide %>% 
  mutate(
    nom_provincia = chartr("ÁÉÍÓÚ", "AEIOU", toupper(nom_provincia))
  )

idiom_wide <- idiom_wide %>% 
  mutate(
    nom_provincia = case_when(
      nom_provincia == "NAZCA" ~ "NASCA",
      TRUE ~ nom_provincia
    )
  )

# Exportamos datos
write.csv(idiom_wide, "lenguas_prov.csv", row.names = FALSE)

# Elecciones 2001-2021 ----

# Importamos los resultados de cada elección
res_2001 <- readxl::read_xlsx("elecciones_pv/LISTA_DE_RESULTADOS_ELECTORALES-ELECCIONES_GENERALES_2001_-_PRESIDENCIAL.xlsx")
res_2006 <- readxl::read_xlsx("elecciones_pv/LISTA_DE_RESULTADOS_ELECTORALES-ELECCIONES_GENERALES_2006_-_PRESIDENCIAL.xlsx")
res_2011 <- readxl::read_xlsx("elecciones_pv/LISTA_DE_RESULTADOS_ELECTORALES-ELECCIONES_GENERALES_2011_-_PRESIDENCIAL.xlsx")
res_2016 <- readxl::read_xlsx("elecciones_pv/LISTA_DE_RESULTADOS_ELECTORALES-ELECCIONES_GENERALES_2016_-_PRESIDENCIAL.xlsx")
res_2021 <- readxl::read_xlsx("elecciones_pv/LISTA_DE_RESULTADOS_ELECTORALES-ELECCIONES_GENERALES_2021_-_PRESIDENCIAL.xlsx")

# Limpiamos los resultados de cada elección

## 2001
res_2001 <- res_2001[c(1,3)]
res_2001 <- res_2001[-c(1, 10, 11),]
colnames(res_2001) <- c("partido", "n_votos")
res_2001$n_votos <- as.numeric(res_2001$n_votos)
res_2001 <- res_2001 %>% 
  mutate(
    p_votos = 100 * n_votos / sum(n_votos),
    puesto = paste0(row_number(), "_puesto"),
    n_eleccion = "2001"
  ) %>% 
  select(-n_votos)

## 2006
res_2006 <- res_2006[c(1,3)]
res_2006 <- res_2006[-c(1, 22, 23),]
colnames(res_2006) <- c("partido", "n_votos")
res_2006$n_votos <- as.numeric(res_2006$n_votos)
res_2006 <- res_2006 %>% 
  mutate(
    p_votos = 100 * n_votos / sum(n_votos),
    puesto = paste0(row_number(), "_puesto"),
    n_eleccion = "2006"
  ) %>% 
  select(-n_votos)

## 2011
res_2011 <- res_2011[c(1,3)]
res_2011 <- res_2011[-c(1, 13, 14),]
colnames(res_2011) <- c("partido", "n_votos")
res_2011$n_votos <- as.numeric(res_2011$n_votos)
res_2011 <- res_2011 %>% 
  mutate(
    p_votos = 100 * n_votos / sum(n_votos),
    puesto = paste0(row_number(), "_puesto"),
    n_eleccion = "2011"
  ) %>% 
  select(-n_votos)

## 2016
res_2016 <- res_2016[c(1,3)]
res_2016 <- res_2016[-c(1, 16, 17),]
colnames(res_2016) <- c("partido", "n_votos")
res_2016$n_votos <- as.numeric(res_2016$n_votos)
res_2016 <- res_2016 %>% 
  mutate(
    p_votos = 100 * n_votos / sum(n_votos),
    puesto = paste0(row_number(), "_puesto"),
    n_eleccion = "2016"
  ) %>% 
  select(-n_votos)

## 2021
res_2021 <- res_2021[c(1,3)]
res_2021 <- res_2021[-c(1, 20, 21),]
colnames(res_2021) <- c("partido", "n_votos")
res_2021$n_votos <- as.numeric(res_2021$n_votos)
res_2021 <- res_2021 %>% 
  mutate(
    p_votos = 100 * n_votos / sum(n_votos),
    puesto = paste0(row_number(), "_puesto"),
    n_eleccion = "2021"
  ) %>% 
  select(-n_votos)

res_all <- rbind(res_2001, res_2006, res_2011, res_2016, res_2021)

# Exportamos datos
write.csv(res_all, "res_all.csv", row.names = FALSE)


























