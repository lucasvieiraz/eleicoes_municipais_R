library(readr) # leitura e importação de dados
library(dplyr) #Manupulação e organização de dados

dados_2004 <- read_delim(
    "votacao_candidato_munzona_2004_MG.csv",
    delim = ";",
    locale = locale(encoding = "Latin1")
)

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