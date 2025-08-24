install.packages("tidyverse")
install.packages("dplyr")
install.packages("sidrar")
install.packages("ggplot2")
install.packages("sf")
install.packages("add_text")
install.packages("geobr")
install.packages("readr")
install.packages("stringr")

library(ggplot2)
library(sf)
library(geobr)
library(tidyverse)
library(dplyr)
library(sidrar)
library(showtext)
library(readxl)

# Carregar fonte Ubuntu
font_add_google("Ubuntu", "Ubuntu")
showtext_auto()

teresina_dados <- read_excel("tabela_teresina.xlsx")

# Tratando os dados
teresina_dados_tratados <- teresina_dados %>% 
  select("favela_comunidade" = `Favela e Comunidade`,
         "cor_raca" = `Cor ou raça`,
         "sexo" = `Sexo`,
         "valor" = Valores)

# Limpando a variável favela e comunidade
library(dplyr)
library(stringr)

teresina_dados_tratados <- teresina_dados_tratados %>%
  mutate(favela_comunidade = str_remove(favela_comunidade, " - Teresina \\(PI\\)"))

# Manipulando os dados 
top15_comunidades <- teresina_dados_tratados %>%
  group_by(favela_comunidade) %>%
  summarise(total = sum(valor, na.rm = TRUE)) %>%
  arrange(desc(total)) %>%
  slice_head(n = 15)

# Criando gráfico de barra horizontal
library(ggplot2)
library(showtext)

font_add_google("Ubuntu", "Ubuntu")
showtext_auto()

ggplot(top15_comunidades, aes(x = reorder(favela_comunidade, total), y = total)) +
  geom_col(fill = "#4682B4") +
  geom_text(aes(label = total), 
            hjust = -0.1, 
            vjust = 0.5, 
            face = "bold", 
            family = "Ubuntu") +
  coord_flip() +
  labs(title = "As 15 mais populosas favelas e comunidades urbanas do município de Teresina (PI)",
       subtitle = "Teresina (PI) - 2022",
       caption = "Fonte: Censo demográfico 2022/IBGE | Autor: João Pedro",
       x = "", y = "") +
  theme_bw(base_family = "Ubuntu") +
  theme(
    legend.position = "none",
    axis.text.x = element_text(vjust = 0.5, face = "bold", family = "Ubuntu", angle = 90, size = 12),
    axis.text.y = element_text(hjust = 0.5, face = "bold", family = "Ubuntu", size = 11),
    plot.title = element_text(face = "bold", family = "Ubuntu", size = 16),
    plot.subtitle = element_text(face = "italic", family = "Ubuntu", size = 13),
    plot.caption = element_text(face = "italic", family = "Ubuntu", size = 14),
    plot.background = element_rect(fill = "#F6EEE3"),
    plot.margin = margin(t = 20, r = 20, b = 5, l = 12)
  )

# População por raça/cor e sexo (removendo "Sem declaração")
raca_cor_sexo <- teresina_dados_tratados %>%
  filter(cor_raca != "Sem declaração") %>%
  group_by(cor_raca, sexo) %>%
  summarise(total = sum(valor, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(total))

# Gráfico de barras horizontal - Raça, Cor e Sexo
ggplot(raca_cor_sexo, aes(x = reorder(cor_raca, total), y = total, fill = sexo)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = total), 
            position = position_dodge(width = 0.9), 
            hjust = -0.1,
            face = "bold", 
            family = "Ubuntu") +
  coord_flip() +
  labs(title = "Favelas e comunidades urbanas de Teresina por Raça/Cor e Sexo",
       subtitle = "Teresina (PI) - 2022",
       caption = "Fonte: Censo demográfico 2022/IBGE | Autor: João Pedro",
       x = "", y = "População") +
  scale_fill_manual(values = c("Homens" = "#1f77b4", "Mulheres" = "#ff7f0e")) +
  theme_bw(base_family = "Ubuntu") +
  theme(
    legend.position = "right",
    legend.title = element_blank(),
    axis.text.x = element_text(vjust = 0.5, face = "bold", family = "Ubuntu", angle = 90, size = 12),
    axis.text.y = element_text(hjust = 0.5, face = "bold", family = "Ubuntu", size = 11),
    plot.title = element_text(face = "bold", family = "Ubuntu", size = 16),
    plot.subtitle = element_text(face = "italic", family = "Ubuntu", size = 13),
    plot.caption = element_text(face = "italic", family = "Ubuntu", size = 14),
    plot.background = element_rect(fill = "#F6EEE3"),
    plot.margin = margin(t = 20, r = 20, b = 5, l = 12)
  )

# Importando base sobre dados de alfabetização
teresina_alfabetizacao <- read_excel("tabela_alfabetizacao_teresina.xlsx")

# Tratamento
teresina_alfabetizacao <- teresina_alfabetizacao %>% 
  select("favela_comunidade" = `Favela e Comunidade Urbana 2022 e Município`,
         "cor_raca" = `Cor ou raça`,
         "sexo" = `Sexo`,
         "valor" = Valores,
         "alfabetizacao" = Alfabetização)

# Nível de alfabetização por sexo
alfabetizacao_sexo <- teresina_alfabetizacao %>%
  group_by(alfabetizacao, sexo) %>%
  summarise(total = sum(valor, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(total))


# Gráfico 1 - Nível de alfabetização por sexo
ggplot(alfabetizacao_sexo, aes(x = reorder(alfabetizacao, total), y = total, fill = sexo)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = total),
            position = position_dodge(width = 0.9),
            hjust = -0.1,
            face = "bold",
            family = "Ubuntu") +
  coord_flip() +
  labs(title = "Favelas e comunidades urbanas por sexo e nível de alfabetização",
       subtitle = "Teresina (PI) - 2022",
       caption = "Fonte: Censo demográfico 2022/IBGE | Autor: João Pedro",
       x = "", y = "População") +
  scale_fill_manual(values = c("Homens" = "#1f77b4", "Mulheres" = "#ff7f0e")) +
  theme_bw(base_family = "Ubuntu") +
  theme(
    legend.position = "right",
    legend.title = element_blank(),
    axis.text.x = element_text(vjust = 0.5, face = "bold", family = "Ubuntu", angle = 90, size = 12),
    axis.text.y = element_text(hjust = 0.5, face = "bold", family = "Ubuntu", size = 11),
    plot.title = element_text(face = "bold", family = "Ubuntu", size = 16),
    plot.subtitle = element_text(face = "italic", family = "Ubuntu", size = 13),
    plot.caption = element_text(face = "italic", family = "Ubuntu", size = 14),
    plot.background = element_rect(fill = "#F6EEE3"),
    plot.margin = margin(t = 20, r = 20, b = 5, l = 12)
  )

# Alfabetização por comunidade
# 1. Calcular total geral por comunidade
totais_comunidade <- teresina_alfabetizacao %>%
  group_by(favela_comunidade) %>%
  summarise(total_geral = sum(valor, na.rm = TRUE), .groups = "drop")

# 2. Selecionar as 15 maiores comunidades
top15 <- totais_comunidade %>%
  slice_max(total_geral, n = 15)

# 3. Trazer de volta a divisão por alfabetização
top15_comunidades <- teresina_alfabetizacao %>%
  filter(favela_comunidade %in% top15$favela_comunidade) %>%
  group_by(favela_comunidade, alfabetizacao) %>%
  summarise(total = sum(valor, na.rm = TRUE), .groups = "drop") %>%
  left_join(top15, by = "favela_comunidade")

# 4. Gráfico ordenado pelo total geral
ggplot(top15_comunidades, aes(x = reorder(favela_comunidade, total_geral), 
                              y = total, fill = alfabetizacao)) +
  geom_col() +
  geom_text(aes(label = total),
            hjust = -0.1,
            face = "bold",
            family = "Ubuntu") +
  coord_flip() +
  labs(title = "As 15 mais populosas favelas e comunidades urbanas por pessoas de 15 anos ou mais de idade por nível de alfabetização",
       subtitle = "Teresina (PI) - 2022",
       caption = "Fonte: Censo demográfico 2022/IBGE | Autor: João Pedro",
       x = "", y = "População") +
  theme_bw(base_family = "Ubuntu") +
  theme(
    legend.position = "right",
    axis.text.x = element_text(vjust = 0.5, face = "bold", family = "Ubuntu", angle = 90, size = 12),
    axis.text.y = element_text(hjust = 0.5, face = "bold", family = "Ubuntu", size = 11),
    plot.title = element_text(face = "bold", family = "Ubuntu", size = 16),
    plot.subtitle = element_text(face = "italic", family = "Ubuntu", size = 13),
    plot.caption = element_text(face = "italic", family = "Ubuntu", size = 14),
    plot.background = element_rect(fill = "#F6EEE3"),
    plot.margin = margin(t = 20, r = 20, b = 5, l = 12)
  )


