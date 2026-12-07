library(readr)
library(dplyr)

dados_1996 <- read_delim(
    "votacao_candidato_munzona_1996_MG.csv",
    delim = ";",
    locale = locale(encoding = "Latin1")
)

prefeitos_1996 <- dados_1996 %>%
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
        DS_SIT_TOT_TURNO,
        QT_VOTOS_NOMINAIS
    )

View(prefeitos_1996)

vereadores_1996 <- dados_1996 %>%
    filter(
        NM_MUNICIPIO == "MARIPA DE MINAS",
        DS_CARGO == "Vereador"
    ) %>%
    select (
        ANO_ELEICAO,
        NM_CANDIDATO,
        SG_PARTIDO,
        NR_PARTIDO,
        NM_COLIGACAO,
        DS_COMPOSICAO_COLIGACAO,
        DS_SIT_TOT_TURNO
    )

    View(vereadores_1996)

vereadores_eleitos_1996 <- vereadores_1996 %>%
    filter (DS_SIT_TOT_TURNO %in% c("ELEITO POR MÉDIA", "ELEITO POR QP", "ELEITO"))

View(vereadores_eleitos_1996)

partidos_1996 <- vereadores_eleitos_1996 %>%
    count (SG_PARTIDO, name = "NUM_VEREADORES") %>%
    arrange(desc(NUM_VEREADORES))

View(partidos_1996)

coligacao_1996 <- vereadores_eleitos_1996 %>%
    count (ANO_ELEICAO, NM_COLIGACAO, DS_COMPOSICAO_COLIGACAO, name = "NUM_VEREADORES") %>%
    arrange(desc(NUM_VEREADORES))

View(coligacao_1996)

grafico_1996 <- vereadores_eleitos_1996 %>%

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
    title = "Número de vereadores eleitos por coligação - 1996",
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


grafico_1996