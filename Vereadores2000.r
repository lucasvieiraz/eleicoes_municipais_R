library(readr)
library(dplyr)

dados_2000 <- read_delim(
  "votacao_candidato_munzona_2000_MG.csv",
  delim = ";",
  locale = locale(encoding = "Latin1")
)

prefeitos_2000 <- dados_2000 %>%
    filter(
        NM_MUNICIPIO == "MARIPA DE MINAS",
        DS_CARGO == "Prefeito"
    ) %>%
    select(
        NM_CANDIDATO,
        SG_PARTIDO,
        NR_PARTIDO,
        NM_COLIGACAO,
        DS_COMPOSICAO_COLIGACAO,
        QT_VOTOS_NOMINAIS
    )

View(prefeitos_2000)

vereadores_2000 <- dados_2000 %>%
  filter(
    NM_MUNICIPIO == "MARIPA DE MINAS",
    DS_CARGO == "Vereador"
  ) %>%
    select(
        ANO_ELEICAO,
        NM_CANDIDATO,
        SG_PARTIDO,
        NR_PARTIDO,
        NM_COLIGACAO,
        DS_COMPOSICAO_COLIGACAO,
        DS_SIT_TOT_TURNO
    )

View(vereadores_2000)


vereadores_eleitos_2000 <- vereadores_2000 %>%
  filter(
    DS_SIT_TOT_TURNO %in% c("ELEITO POR QP", "ELEITO", "ELEITO POR MÉDIA")
  ) %>%
  select(
    ANO_ELEICAO,
    NM_CANDIDATO,
    SG_PARTIDO,
    NR_PARTIDO,
    NM_COLIGACAO,
    DS_COMPOSICAO_COLIGACAO
  )

View(vereadores_eleitos_2000)


partidos_2000 <- vereadores_eleitos_2000 %>%
  count(SG_PARTIDO, name = "NUM_VEREADORES") %>%
  arrange(desc(NUM_VEREADORES))

View(partidos_2000)

tabela_coligacoes <- vereadores_eleitos_2000 %>%
  count(
    ANO_ELEICAO,
    NM_COLIGACAO,
    DS_COMPOSICAO_COLIGACAO,
    name = "NUM_VEREADORES"
  ) %>%
  arrange(desc(NUM_VEREADORES))

View(tabela_coligacoes)

library(ggplot2)

grafico_2000 <- vereadores_eleitos_2000 %>%

  count(
    NM_COLIGACAO,
    DS_COMPOSICAO_COLIGACAO,
    name = "NUM_VEREADORES"
  ) %>%

  mutate(
    COLIGACAO = paste(
      NM_COLIGACAO,
      DS_COMPOSICAO_COLIGACAO,
      sep = "\n"
    )
  ) %>%

  ggplot(aes(
    x = COLIGACAO,
    y = NUM_VEREADORES
  )) +

  geom_col() +

  labs(
    title = "Número de vereadores eleitos por coligação - 2000",
    subtitle = "Maripá de Minas - MG",
    x = "Coligação e composição partidária",
    y = "Número de vereadores eleitos"
  ) +

  theme_minimal() +

  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 8
    )
  )

# Exibir gráfico
grafico_2000