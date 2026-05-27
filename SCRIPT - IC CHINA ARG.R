#instalamos o activamos las librerías
#install.packages("tidyverse")
#install.packages("openxlsx")
#install.packages("ggplot2")
#install.packages("dplyr")


library(openxlsx)
library(tidyverse)
library(dplyr)
library(ggplot2)
library(stringr)
options(scipen = 999)

#abrimos la base con la que vamos a trabajar -en este caso impos y expos de Arg a China y EEUU
#entre 2020 y 2026 (https://estadisticas.mercosur.int/) 


base_datos_china = read.xlsx("C:/Users/viole/OneDrive/Documentos/Otro/Clase 22/NCM_2026-05-22 (2).xlsx")

#ver estructura de la base
summary(base_datos_china)
head(base_datos_china)
tail(base_datos_china)
colnames(base_datos_china)
colSums(is.na(base_datos_china)) 
unique(base_datos_china$NCM)

#limpiar = quiero que NCM sea número no character y no quiero tener datos sin específicar
#(NCM == 9)
base_limpia_china = base_datos_china %>% 
  filter(!NCM %in% c("9998", "9999"))
#-otros filtros posibles
animales = base_limpia_china %>% 
  filter(str_starts(NCM, "01|02|03|04|05"))
animales_2026 = animales %>% 
  filter(Año == 2026)

#creación de columnas útiles (NCM a nivel sección)
#Fuente: https://www.argentina.gob.ar/sites/default/files/nomenclatura_comun_del_mercosur_ncm.pdf

base_limpia_china = base_limpia_china |>
  mutate(
    secciones = case_when(
      str_starts(NCM, "01") | str_starts(NCM, "02") | str_starts(NCM, "03") |
        str_starts(NCM, "04") | str_starts(NCM, "05") ~ "Animales vivos y productos del reino animal",
        str_starts(NCM, "06") | str_starts(NCM, "07") | str_starts(NCM, "08") |
        str_starts(NCM, "09") | str_starts(NCM, "10") | str_starts(NCM, "11") |
        str_starts(NCM, "12") | str_starts(NCM, "13") | str_starts(NCM, "14") ~ "Productos del reino vegetal",
        str_starts(NCM, "15") ~ "Grasas y aceites animales o vegetales",
        str_starts(NCM, "16") | str_starts(NCM, "17") | str_starts(NCM, "18") |
        str_starts(NCM, "19") | str_starts(NCM, "20") | str_starts(NCM, "21") |
        str_starts(NCM, "22") | str_starts(NCM, "23") | str_starts(NCM, "24") ~  "Productos de las industrias alimentarias; bebidas y tabaco",
        str_starts(NCM, "25") | str_starts(NCM, "26") | str_starts(NCM, "27") ~  "Productos minerales",
        str_starts(NCM, "28") | str_starts(NCM, "29") | str_starts(NCM, "30") |
        str_starts(NCM, "31") | str_starts(NCM, "32") | str_starts(NCM, "33") |
        str_starts(NCM, "34") | str_starts(NCM, "35") | str_starts(NCM, "36") |
        str_starts(NCM, "37") | str_starts(NCM, "38") ~ "Productos de las industrias químicas",
        str_starts(NCM, "39") | str_starts(NCM, "40") ~ "Plástico y caucho",
        str_starts(NCM, "41") | str_starts(NCM, "42") | str_starts(NCM, "43") ~ "Pieles, cueros y peletería",
        str_starts(NCM, "44") | str_starts(NCM, "45") | str_starts(NCM, "46") ~ "Madera, carbón vegetal y corcho",
        str_starts(NCM, "47") | str_starts(NCM, "48") | str_starts(NCM, "49") ~ "Pasta de madera, papel y cartón",
        str_starts(NCM, "50") | str_starts(NCM, "51") | str_starts(NCM, "52") |
        str_starts(NCM, "53") | str_starts(NCM, "54") | str_starts(NCM, "55") |
        str_starts(NCM, "56") | str_starts(NCM, "57") | str_starts(NCM, "58") |
        str_starts(NCM, "59") | str_starts(NCM, "60") | str_starts(NCM, "61") |
        str_starts(NCM, "62") | str_starts(NCM, "63") ~ "Materias textiles y sus manufacturas", 
        str_starts(NCM, "64") | str_starts(NCM, "65") | str_starts(NCM, "66") |
        str_starts(NCM, "67") ~ "Calzado, sombreros y artículos análogos",
        str_starts(NCM, "68") | str_starts(NCM, "69") | str_starts(NCM, "70") ~ "Manufacturas de piedra, yeso, cemento, cerámica y vidrio",
        str_starts(NCM, "71") ~ "Perlas, piedras y metales preciosos; bisutería",
        str_starts(NCM, "72") | str_starts(NCM, "73") | str_starts(NCM, "74") |
        str_starts(NCM, "75") | str_starts(NCM, "76") | str_starts(NCM, "78") |
        str_starts(NCM, "79") | str_starts(NCM, "80") | str_starts(NCM, "81") |
        str_starts(NCM, "82") | str_starts(NCM, "83") ~ "Metales comunes y sus manufacturas",
        str_starts(NCM, "84") | str_starts(NCM, "85") ~ "Máquinas, aparatos y material eléctrico",  
        str_starts(NCM, "86") | str_starts(NCM, "87") | str_starts(NCM, "88") |
        str_starts(NCM, "89") ~ "Material de transporte", 
        str_starts(NCM, "90") | str_starts(NCM, "91") | str_starts(NCM, "92") ~ "Instrumentos de óptica, relojería e instrumentos musicales",
        str_starts(NCM, "93") ~  "Armas y municiones", 
        str_starts(NCM, "94") | str_starts(NCM, "95") | str_starts(NCM, "96") ~ "Mercancías y productos diversos",
        str_starts(NCM, "97") ~ "Objetos de arte, de colección o de antigüedad",
      TRUE ~ "Sin clasificar"
    )
  )

table(base_limpia_china$secciones)

#repito el procedimiento para EEUU
base_datos_estados_unidos = read.csv("C:/Users/viole/OneDrive/Documentos/Otro/Clase 22/NCM_EEUU.csv", header = TRUE, sep = ",")
summary(base_datos_estados_unidos)
#notan algo distinto?
unique(base_datos_estados_unidos$NCM)
base_limpia_eeuu = base_datos_estados_unidos %>% 
  mutate(NCM = as.character(NCM),
         NCM = if_else(nchar(NCM) == 3, paste0("0", NCM), NCM))
unique(base_limpia_eeuu$NCM)
base_limpia_eeuu = base_limpia_eeuu %>% 
  filter(!NCM %in% c("9998", "9999"))
base_limpia_eeuu = base_limpia_eeuu |>
  mutate(
    secciones = case_when(
      str_starts(NCM, "01") | str_starts(NCM, "02") | str_starts(NCM, "03") |
      str_starts(NCM, "04") | str_starts(NCM, "05") ~ "Animales vivos y productos del reino animal",
      str_starts(NCM, "06") | str_starts(NCM, "07") | str_starts(NCM, "08") |
      str_starts(NCM, "09") | str_starts(NCM, "10") | str_starts(NCM, "11") |
      str_starts(NCM, "12") | str_starts(NCM, "13") | str_starts(NCM, "14") ~ "Productos del reino vegetal",
      str_starts(NCM, "15") ~ "Grasas y aceites animales o vegetales",
      str_starts(NCM, "16") | str_starts(NCM, "17") | str_starts(NCM, "18") |
      str_starts(NCM, "19") | str_starts(NCM, "20") | str_starts(NCM, "21") |
      str_starts(NCM, "22") | str_starts(NCM, "23") | str_starts(NCM, "24") ~  "Productos de las industrias alimentarias; bebidas y tabaco",
      str_starts(NCM, "25") | str_starts(NCM, "26") | str_starts(NCM, "27") ~  "Productos minerales",
      str_starts(NCM, "28") | str_starts(NCM, "29") | str_starts(NCM, "30") |
      str_starts(NCM, "31") | str_starts(NCM, "32") | str_starts(NCM, "33") |
      str_starts(NCM, "34") | str_starts(NCM, "35") | str_starts(NCM, "36") |
      str_starts(NCM, "37") | str_starts(NCM, "38") ~ "Productos de las industrias químicas",
      str_starts(NCM, "39") | str_starts(NCM, "40") ~ "Plástico y caucho",
      str_starts(NCM, "41") | str_starts(NCM, "42") | str_starts(NCM, "43") ~ "Pieles, cueros y peletería",
      str_starts(NCM, "44") | str_starts(NCM, "45") | str_starts(NCM, "46") ~ "Madera, carbón vegetal y corcho",
      str_starts(NCM, "47") | str_starts(NCM, "48") | str_starts(NCM, "49") ~ "Pasta de madera, papel y cartón",
      str_starts(NCM, "50") | str_starts(NCM, "51") | str_starts(NCM, "52") |
      str_starts(NCM, "53") | str_starts(NCM, "54") | str_starts(NCM, "55") |
      str_starts(NCM, "56") | str_starts(NCM, "57") | str_starts(NCM, "58") |
      str_starts(NCM, "59") | str_starts(NCM, "60") | str_starts(NCM, "61") |
      str_starts(NCM, "62") | str_starts(NCM, "63") ~ "Materias textiles y sus manufacturas", 
      str_starts(NCM, "64") | str_starts(NCM, "65") | str_starts(NCM, "66") |
      str_starts(NCM, "67") ~ "Calzado, sombreros y artículos análogos",
      str_starts(NCM, "68") | str_starts(NCM, "69") | str_starts(NCM, "70") ~ "Manufacturas de piedra, yeso, cemento, cerámica y vidrio",
      str_starts(NCM, "71") ~ "Perlas, piedras y metales preciosos; bisutería",
      str_starts(NCM, "72") | str_starts(NCM, "73") | str_starts(NCM, "74") |
      str_starts(NCM, "75") | str_starts(NCM, "76") | str_starts(NCM, "78") |
      str_starts(NCM, "79") | str_starts(NCM, "80") | str_starts(NCM, "81") |
      str_starts(NCM, "82") | str_starts(NCM, "83") ~ "Metales comunes y sus manufacturas",
      str_starts(NCM, "84") | str_starts(NCM, "85") ~ "Máquinas, aparatos y material eléctrico",  
      str_starts(NCM, "86") | str_starts(NCM, "87") | str_starts(NCM, "88") |
      str_starts(NCM, "89") ~ "Material de transporte", 
      str_starts(NCM, "90") | str_starts(NCM, "91") | str_starts(NCM, "92") ~ "Instrumentos de óptica, relojería e instrumentos musicales",
      str_starts(NCM, "93") ~  "Armas y municiones", 
      str_starts(NCM, "94") | str_starts(NCM, "95") | str_starts(NCM, "96") ~ "Mercancías y productos diversos",
      str_starts(NCM, "97") ~ "Objetos de arte, de colección o de antigüedad",
      TRUE ~ "Sin clasificar"
    )
  )

#unir bases 
base_limpia_china = base_limpia_china %>% 
  mutate(País = "China")
base_limpia_eeuu = base_limpia_eeuu %>% 
  mutate(País = "Estados Unidos")
bases_unidas = bind_rows(base_limpia_china, base_limpia_eeuu)
colnames(bases_unidas)
#resultados
evolución_ambos = bases_unidas %>% 
  filter(!Año %in% c(2020, 2026)) %>% 
  group_by(País, Año) %>% 
  summarise(exportaciones = sum(Volumen.Exports),
            importaciones = sum(Volumen.Imports))

ggplot(evolución_ambos, aes(x = Año, y = exportaciones/ 1000000000, color = País)) +
  geom_line(size = 1)+
  theme_minimal() + 
  labs(
    title = "Evolución de las cantidades exportadas por país",
    subtitle = "(en miles de millones)",
    x = "Año",
    y = "Volumen",
  )

variacion_seccion_pais = bases_unidas %>% 
  filter(Año %in% c(2024, 2025)) %>% 
  group_by(Año, secciones) %>% 
  summarise(exportaciones = sum(Volumen.Exports)) %>% 
  pivot_wider(names_from = Año, values_from = exportaciones) %>% 
  mutate(variaciones = (`2025` / `2024` - 1) * 100)

ggplot(variacion_seccion_pais, aes(x = reorder(secciones, variaciones), y = variaciones)) +
  geom_col(fill = "steelblue") + #
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(
    title = "Variación porcentual de exportaciones (2024 vs 2025)",
    subtitle = "Por sección NCM",
    y = "Variación (%)",
    x = NULL
  )

#otra opcion para que los nombres largos no molesten (width)
ggplot(variacion_seccion_pais, aes(x = reorder(str_wrap(secciones, width = 20), variaciones), y = variaciones)) +
  geom_col(fill = "steelblue") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, size = 7))+
  labs(
    title = "Variación porcentual de exportaciones (2024 vs 2025)",
    y = "Variación (%)",
    x = NULL
  )


