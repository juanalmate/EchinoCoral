#Abro librerías
library(readxl)
library(ggplot2)
library(dplyr)
library(tidyverse)
library(rstatix)
library(car)
library(dunn.test)

#Descargo los datos

datos <- read_xlsx("C:/Users/juanm/Desktop/EchinoCoral.xlsx")
#View(datos)

#Filtro especies no deseadas de equinodermos por su baja baja densidad poblacional

fdatos <- datos %>%
  select(transect_numer:sponge_brittle) 

#Agrupo los datos para no seudorrepilcar bajo recomendación de la profesora

afdatos <- fdatos %>%
  group_by(site, transect_numer, quadrat_number)

#View(afdatos)

#Deseo determinar si hay diferencias significativas en las abundancias de 2 especies de equinodermos
# Utilizo el tipo de Coral: Duro o Suave
# Utilizo la salud del Coral: Vivo o Muerto
#Utilizo una combinación de Tipo de coral y Salud de Coral
#Reviso si se cumplen los supuestos de ANOVA

#Verificación de supuestos de normalidad estadística 
#Utilizo la prueba de Shapiro.Wilk

#Por tipo de coral para erizos
shapiro.test(afdatos$reef_urchin[afdatos$coral_type == "hard"])
shapiro.test(afdatos$reef_urchin[afdatos$coral_type == "soft"])

#Por salud de coral para erizos
shapiro.test(afdatos$sponge_brittle[afdatos$live_or_dead == "live"])
shapiro.test(afdatos$sponge_brittle[afdatos$live_or_dead == "dead"])

#Por tipo de coral para estrellas
shapiro.test(afdatos$sponge_brittle[afdatos$coral_type == "hard"])
shapiro.test(afdatos$sponge_brittle[afdatos$coral_type == "soft"])

#Por salud de coral psponge_brittle#Por salud de coral para estrellas
shapiro.test(afdatos$reef_urchin[afdatos$live_or_dead == "live"])
shapiro.test(afdatos$reef_urchin[afdatos$live_or_dead == "dead"])

#Verificación de supuestos de Homogeneidad de varianzas
#Utilizo la prueba de Levene

#Por tipo de coral para erizos
leveneTest(reef_urchin ~ coral_type, data = afdatos)

#Por salud de coral para erizos
leveneTest(reef_urchin ~ live_or_dead, data = afdatos)

#Por tipo de coral para estrellas
leveneTest(sponge_brittle ~ coral_type, data = afdatos)

#Por salud de coral para estrellas
leveneTest(sponge_brittle ~ live_or_dead, data = afdatos)

#Tras descartar la posibilidad de un ANOVA procedo a
#Welch ANOVA para los erizos

#Por tipo de coral para erizos
oneway.test(reef_urchin ~ coral_type, data = afdatos, var.equal = FALSE)

#Por salud de coral para erizos
oneway.test(reef_urchin ~ live_or_dead, data = afdatos, var.equal = FALSE)

#Utilizo la prueba post-hoc para determinar donde están las diferencias
#Games-Howell

#Por tipo de coral para erizos
games_howell_test(as.data.frame(afdatos), reef_urchin ~ coral_type)

#Por salud de coral para erizos
#games_howell_test(as.data.frame(afdatos), reef_urchin ~ live_or_dead)



#Estos otros datos los evalué utilizando la prueba de Kruskal Wallis
#Por salud de coral para erizos
kruskal.test(reef_urchin ~ live_or_dead, data = afdatos)

#Por tipo de coral para estrellas
kruskal.test(sponge_brittle ~ coral_type, data = afdatos)

#Por salud de coral para estrellas
kruskal.test(sponge_brittle ~ live_or_dead, data = afdatos)


#Comparación de tipo coral x salud del coral
mixdatos <- afdatos %>%
  mutate(tipo.salud = interaction(coral_type, live_or_dead, sep = "."))

#En erizos
kruskal.test(reef_urchin ~ tipo.salud, data = as.data.frame(mixdatos))
#Identifico qu hay diferencias significativas

#Identificar donde hay diferencias significativas. Utilizo la prueba de Dunn.
dunn_test(as.data.frame(mixdatos),
          reef_urchin ~ tipo.salud,
          p.adjust.method = "bonferroni")

#En estrellas
kruskal.test(sponge_brittle ~ tipo.salud, data = as.data.frame(mixdatos))
#No hay diferencias

#No obstante, igual escribo el código de la prueba de Dunn como su hubiesen diferencias
dunn_test(as.data.frame(mixdatos),
          sponge_brittle ~ tipo.salud,
          p.adjust.method = "bonferroni")

#Para asegurar que los boxplots salgan en el orden que deseo
#De no hacer este paso, los boxplots no son uniformes

afdatos$live_or_dead <- factor(
  afdatos$live_or_dead,
  levels = c("live", "dead")
)

#Genero ggplot para abundancia de erizos por tipo de coral
erizo.tipo <- ggplot(afdatos, aes(x = coral_type, y = reef_urchin, fill= coral_type)) +
         geom_boxplot() +
  scale_fill_manual(
    name = "Coral Type",
    values = c("#377EB8", "#E41A1C"),
    labels = c("Hard", "Soft")
  ) +
         labs (x = "Coral Type", y = "Reef Urchin Abundance" )+
         theme_minimal()

#Genero ggplot para abundancia de erizos por salud de coral
erizo.salud <- ggplot(afdatos, aes(x = live_or_dead, y = reef_urchin, fill= live_or_dead)) +
  geom_boxplot() +
  scale_fill_manual(
    name = "Coral Health",
    values = c("#1b9e77", "#d95f02"),
    labels = c("Live", "Dead")
  ) +
  labs (x = "Coral Health", y = "Reef Urchin Abundance" )+
  theme_minimal()

#Genero ggplot para abundancia de estrellas por tipo de coral
estrella.tipo <- ggplot(afdatos, aes(x = coral_type, y = sponge_brittle, fill= coral_type)) +
  geom_boxplot() +
  scale_fill_manual(
    name = "Coral Type",
    values = c("#377EB8", "#E41A1C"),
    labels = c("Hard", "Soft")
  ) +
  labs (x = "Coral Type", y = "Sponge Brittle Abundance" )+
  theme_minimal()

#Genero ggplot para abundancia de estrellas por salud de coral
estrella.salud <- ggplot(afdatos, aes(x = live_or_dead, y = sponge_brittle, fill= live_or_dead)) +
  geom_boxplot() +
  scale_fill_manual(
    name = "Coral Health",
    values = c("#1b9e77", "#d95f02"),
    labels = c("Live", "Dead")
  ) +
  labs (x = "Coral Health", y = "Sponge Brittle Abundance" )+
  theme_minimal()

##Para asegurar que los boxplots salgan en el orden que deseo
#De no hacer este paso, los boxplots no son uniformes

mixdatos$tipo.salud <- factor(
  mixdatos$tipo.salud,
  levels = c("hard.live", "hard.dead", "soft.live", "soft.dead")
)
#Genero boxplot mixto para Erizos

erizo.mix <- ggplot(mixdatos, aes(x = tipo.salud, y = reef_urchin, fill= tipo.salud)) +
  geom_boxplot() +
  scale_fill_manual(
    name = "Coral Type And Health",
    values = c("#377EB8", "#E41A1C", "#1b9e77", "#d95f02"),
    labels = c("Hard Live", "Hard Dead",
               "Soft Live", "Soft Dead")
  ) +
  scale_x_discrete(labels = c("hard.live" = "Hard Live Coral", "soft.live" = "Soft live Coral", 
                              "hard.dead" = "Hard Dead Coral", "soft.dead" = "Soft Dead Coral")) +
  labs (x = "Coral Type and Health", y = "Reef Urchin Abundance" )+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Boxplot mixto para estrellas
estrella.mixto <- ggplot(mixdatos, aes(x = tipo.salud, y = sponge_brittle, fill= tipo.salud)) +
  geom_boxplot() +
  scale_fill_manual(
    name = "Coral Type And Health",
    values = c("#377EB8", "#E41A1C", "#1b9e77", "#d95f02"),
    labels = c("Hard Live", "Hard Dead",
               "Soft Live", "Soft Dead")
  ) +
  scale_x_discrete(labels = c("hard.live" = "Hard Live Coral", "soft.live" = "Soft live Coral", 
                              "hard.dead" = "Hard Dead Coral", "soft.dead" = "Soft Dead Coral")) +
  labs (x = "Coral Type and Health", y = "Sponge Brittle Abundance" )+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Adjunto el código para descargar las imágenes

# ggsave(
#   filename = "erizo_tipo.png",
#   plot = erizo.tipo,
#   width = 6,
#   height = 4,
#   dpi = 300
# )
# 

#ggsave(
  #   filename = "erizo_salud.png",
  #   plot = erizo.salud,
  #   width = 6,
  #   height = 4,
  #   dpi = 300
  # )

#ggsave(
#   filename = "erizo_mix.png",
#   plot = erizo.mix,
#   width = 6,
#   height = 4,
#   dpi = 300
# )


# ggsave(
#   filename = "estrella_tipo.png",
#   plot = estrella.tipo,
#   width = 6,
#   height = 4,
#   dpi = 300
# )
# 

#ggsave(
#   filename = "estrella_salud.png",
#   plot = estrella.salud,
#   width = 6,
#   height = 4,
#   dpi = 300
# )

#ggsave(
#   filename = "estrella_mix.png",
#   plot = erizo.mix,
#   width = 6,
#   height = 4,
#   dpi = 300
# )
