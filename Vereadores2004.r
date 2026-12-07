library(readr) # leitura e importação de dados
library(dplyr) #Manupulação e organização de dados

dados_2004 <- read_delim(
    "votacao_candidato_munzona_2004_MG.csv",
    delim = ";",
    locale = locale(encoding = "Latin1")
)

prefeitos_2004 <- dados_2004 %>%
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

View(prefeitos_2004)

Vereadores_2004 <- dados_2004 %>%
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

View(Vereadores_2004)

Vereadores_eleitos_2004 <- Vereadores_2004 %>%
    filter(
        DS_SIT_TOT_TURNO %in% c("ELEITO POR QP", "ELEITO", "ELEITO POR MÉDIA")
    )

View(Vereadores_eleitos_2004)

partidos_2004 <- Vereadores_eleitos_2004 %>%
    count(SG_PARTIDO, name = "NUM_VEREADORES") %>%
    arrange(desc(NUM_VEREADORES))

View(partidos_2004)

tabela_coligacaoes <- Vereadores_eleitos_2004 %>%
    count(
        ANO_ELEICAO,
        NM_COLIGACAO,
        DS_COMPOSICAO_COLIGACAO,
        Name = "NUM_VEREADORES"
    ) %>%
    arrange(desc(ANO_ELEICAO))

View(tabela_coligacaoes)


library(ggplot2)

grafico_2004 <- Vereadores_eleitos_2004 %>%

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
    title = "Número de vereadores eleitos por coligação - 2004",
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


grafico_2004