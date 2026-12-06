library(readr)
library(dplyr)

dados_2000 <- read_delim(
  "votacao_candidato_munzona_2000_MG.csv",
  delim = ";",
  locale = locale(encoding = "Latin1")
)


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
  arrange(ANO_ELEICAO)

View(tabela_coligacoes)