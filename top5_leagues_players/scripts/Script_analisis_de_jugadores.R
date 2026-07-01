#Título: Script para el análisis de los jugadores de las top 5 ligas europeas.
#Autor: Darío Zamudio Vanegas
#Fecha de creación: Viernes 26 de Junio de 2026


library(DT)
library(readr)
library(ggplot2)
library(dplyr)
library(forcats)

top5_players <- read_csv("top5_leagues_players/data/players_data-2024_2025.csv", show_col_types = FALSE)

head(top5_players)
dim(top5_players)
names(top5_players)
glimpse(top5_players)

colSums(is.na(top5_players))

top5_limpio <- top5_players %>% 
  select(Player,Nation,Pos, Squad, Comp, Age, Min, Gls, Ast, CrdY, CrdR, xG, SCA, PrgP, Tkl, Int) %>% 
  filter(Pos != "GK") %>% 
  filter(Min >= 180) %>% 
  filter(!is.na(Nation)) %>% 
  filter(!is.na(Age))

top5_limpio
head(top5_limpio)
dim(top5_limpio)
names(top5_limpio)
colSums(is.na(top5_limpio))




#Pregunta 1
datos_edad <- top5_limpio %>% 
  select(Age, Comp)

datos_edad

datos_edad %>%
  ggplot(aes(x = Age, fill = Comp)) +
  geom_histogram(binwidth =  1, position = "identity", alpha=0.5) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "Distribución de edades en las top 5 ligas europeas",
    x = "Edad (años)",
    y = "Cantidad de Jugadores"
  ) +
  theme_minimal()



#Pregunta 2
datos_extranjeros <- top5_limpio %>% 
  filter(!Nation %in% c("eng ENG", "es ESP", "it ITA", "de GER", "fr FRA")) %>% 
  select(Nation) %>% 
  group_by(Nation) %>% 
  summarise(Total = n()) %>% 
  arrange(desc(Total)) %>% 
  slice_head(n = 15)

datos_extranjeros


datos_extranjeros %>%
  mutate(Nation = reorder(Nation, Total)) %>% 
  ggplot(aes(x = Nation, y= Total,fill = Total)) +
  geom_col() +
  coord_flip() +
  scale_fill_gradient(
    low = "#80BCBD",
    high = "#FF6868"
  ) +
  labs(
    title = "Top 15 nacionalidades extranjeras con mayor prescencia",
    x = "Nacionalidad",
    y = "Número de jugadores"
  ) +
  theme_minimal()


#Pregunta 3
datos_defensivos <- top5_limpio %>% 
  select(Comp, Tkl)

datos_defensivos

datos_defensivos %>%
  ggplot(aes(x = Comp, y = Tkl, fill = Comp)) +
  geom_boxplot() +
  scale_fill_viridis_d(option = "mako") +
  labs(
    title = "Comparativa de tacles realizados por jugador según la liga",
    x = "Liga",
    y = "Número de Tacles por temporada"
  ) +
  theme_minimal()


#Pregunta 4

datos_minutos_jovenes <- top5_limpio %>% 
  mutate(Grupo_Edad = if_else(Age < 21, "Menor de 21", "21 o más")) %>% 
  group_by(Comp, Grupo_Edad) %>% 
  summarise(Minutos_Totales = sum(Min, na.rm = TRUE)) %>% 
  ungroup()

datos_minutos_jovenes

datos_minutos_jovenes %>%
  ggplot(aes(x = Comp, y = Minutos_Totales, fill = Grupo_Edad)) +
  geom_col(position = "fill") +
  scale_fill_manual(values= c("#FF6868","#80BCBD"))+
  labs(
    title = "Proporción de minutos otorgados a jugadores jóvenes por liga",
    x = "Liga",
    y = "Porcentaje de minutos (%)"
  ) +
  theme_minimal()



#Pregunta 5

datos_sca_posicion <- top5_limpio %>% 
  select(Pos, SCA)

datos_sca_posicion


datos_sca_posicion %>%
  ggplot(aes(x = Pos, y = SCA, fill = Pos)) +
  geom_violin(trim = FALSE, draw_quantiles = c(0.25,0.5,0.75)) +
  scale_fill_brewer(palette = "Pastel1")+
  labs(
    title = "Distribución de las acciones creadoras de tiro (SCA) por posición",
    x = "Posición en el campo",
    y = "Métrica SCA por temporada"
  ) +
  theme_minimal()

