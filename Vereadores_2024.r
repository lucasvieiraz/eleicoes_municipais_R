library(readr)
library(dplyr)

dados_2024 <- read_delim(
    "votacao_candidato_munzona_2024_MG.csv",
    delim = ";",
    locale = locale(encoding = "Latin1")
)

prefeitos_2024 <- dados_2024 %>%
    filter(
        NM_MUNICIPIO == "MARIPÁ DE MINAS",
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

View(prefeitos_2024)

vereadores_2024 <- dados_2024 %>%
    filter(
        NM_MUNICIPIO == "MARIPÁ DE MINAS",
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

    View(vereadores_2024)

vereadores_eleitos_2024 <- vereadores_2024 %>%
    filter (DS_SIT_TOT_TURNO %in% c("ELEITO POR MÉDIA", "ELEITO POR QP", "ELEITO"))

View(vereadores_eleitos_2024)

partidos_2024 <- vereadores_eleitos_2024 %>%
    count (SG_PARTIDO, name = "NUM_VEREADORES") %>%
    arrange(desc(NUM_VEREADORES))

View(partidos_2024)

coligacao_2024 <- vereadores_eleitos_2024 %>%
    count (ANO_ELEICAO, NM_COLIGACAO, DS_COMPOSICAO_COLIGACAO, name = "NUM_VEREADORES") %>%
    arrange(desc(NUM_VEREADORES))

View(coligacao_2024)


grafico_2024 <- vereadores_eleitos_2024 %>%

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
    title = "Número de vereadores eleitos por coligação - 2024",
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


grafico_2024