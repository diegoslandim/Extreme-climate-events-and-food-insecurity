# Abrindo dados do Saldanha

#install.packages("arrow")
library(arrow)
library(dplyr)
library(lubridate)
library(tidyr)
library(sf)
library(geobr)

# Vou trabalhar a nível de RM/RIDE.
# Filtrar RM/RIDE
rms_ibge <- read_metro_area(year = 2018)

# Lista exata das 21 RMs/RIDEs da PNAD conforme a grafia do geobr (2018)
rms_pnad <- c(
  "RM Manaus", 
  "RM Belém", 
  "RM Macapá", 
  "RM Grande São Luís",
  "RIDE TERESINA - Região Integrada de Desenvolvimento da Grande Teresina",
  "RM Fortaleza", 
  "RM Natal", 
  "RM João Pessoa", 
  "RM Recife",
  "RM Maceió", 
  "RM Aracaju", 
  "RM Salvador", 
  "RM Belo Horizonte",
  "RM Grande Vitória", 
  "RM Rio de Janeiro", 
  "RM São Paulo",
  "RM Curitiba", 
  "RM Florianópolis", 
  "RM Porto Alegre",
  "RM Vale do Rio Cuiabá", 
  "RM Goiânia"
)

# Filtrar os municípios alvo (removendo a geometria e excluindo Timon-MA da RIDE Teresina)
municipios_alvo <- rms_ibge %>%
  sf::st_drop_geometry() %>%
  filter(name_metro %in% rms_pnad) %>%
  filter(!(grepl("Teresina", name_metro) & abbrev_state == "MA")) %>%
  select(code_muni, name_muni, abbrev_state, name_metro)

# Conferir quantas RMs únicas restaram (deve retornar 21)
n_distinct(municipios_alvo$name_metro)


# EXTRAIR DADOS PARQUET - INCLUSIVE 2023
# CAMINHO DOS DADOS
caminho <- "C:/Users/IPPDS/Desktop/Diego/2026/Artigo_Lorena/Dados.Saldanha"

caminho_2023 <- file.path(caminho, "dados.2023")

# FUNÇÃO PARA PADRONIZAR A LEITURA
ler_parquet <- function(arquivo) {
  read_parquet(arquivo) %>%
    mutate(
      date = as.Date(date),
      code_muni = as.character(code_muni)
    )
}

# 1. TEMPERATURA MÍNIMA: 1985–2023
df_temperature_min <- bind_rows(
  ler_parquet(file.path(caminho, "2m_temperature_min.parquet")),
  ler_parquet(file.path(caminho_2023, "2023_2m_temperature_min.parquet"))
) %>%
  filter(
    date >= as.Date("1985-01-01"),
    code_muni %in% as.character(municipios_alvo$code_muni)
  )

unique(df_temperature_min$name)

# ATENCAO EU PRECISO VERIFICAR SE EXTRAIR MINIMA OU MEDIA DA MINIMA
# Filtrar exclusivamente a temperatura mínima diária 
df_MinTemp <- df_temperature_min %>%
  filter(name == "2m_temperature_min_min")

summary(df_MinTemp)
head(df_MinTemp)

# CALCULAR INDICADOR FD - FROST DAYS
df_FD <- df_MinTemp %>%
  mutate(
    ano = year(date),
    tn_celsius = value - 273.15
  ) %>%
  group_by(code_muni, ano) %>%
  summarise(
    FD = sum(tn_celsius < 0, na.rm = TRUE),
    n_dias = sum(!is.na(tn_celsius)),
    .groups = "drop"
  )

summary(df_FD)

# MUNICIPIOS COM MAIS GEADA
df_FD %>%
  arrange(desc(FD)) %>%
  select(code_muni, ano, FD, n_dias) %>%
  head(20)

# MEDIA MOVEL
#install.packages("slider")
library(slider)


df_FD_movel <- df_FD %>%
  arrange(code_muni, ano) %>%
  group_by(code_muni) %>%
  mutate(
    FD_5anos = slide_index_dbl(
      .x = FD,
      .i = ano,
      .f = ~ {
        if (length(.x) == 5) {
          mean(.x)
        } else {
          NA_real_
        }
      },
      .before = 4,
      .complete = TRUE
    ),
    ano_referencia = ano + 1
  ) %>%
  ungroup() %>%
  filter(!is.na(FD_5anos)) %>%
  select(code_muni, ano_referencia, FD_5anos)

# conferir
df_FD_movel %>%
  summarise(
    primeiro_ano = min(ano_referencia),
    ultimo_ano = max(ano_referencia),
    total_municipios = n_distinct(code_muni),
    total_observacoes = n()
  )

# JUNTAR
FROST_DAYS <- bind_rows(df_FD, df_FD_movel) %>%
  group_by(code_muni, ano) %>%
  summarise(
    FD = sum(FD, na.rm = TRUE),
    n_dias = sum(n_dias, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(code_muni, ano)

FROST_DAYS <- FROST_DAYS %>%
  filter(
    ano > 2016,
    substr(as.character(code_muni), 1, 1) == "4"
  )

# Salvar a base
write.csv(FROST_DAYS, "FROST_DAYS.csv")


teste_fd <- read.csv("C:/Users/IPPDS/Desktop/Diego/2026/Artigo_Lorena/Dados.Saldanha/FROST_DAYS.csv")



# 2. PRECIPITAÇÃO: 1985–2023
options(scipen = 999)

df_total_precipitation_sum <- bind_rows(
  ler_parquet(file.path(caminho, "total_precipitation_sum.parquet")),
  ler_parquet(file.path(caminho_2023, "2023_total_precipitation_sum.parquet"))
) %>%
  filter(date >= as.Date("1985-01-01"))


unique(df_total_precipitation_sum$name)

head(df_total_precipitation_sum)

# FILTRAR APENAS PRECIPITACAO MEDIA
df_Precip <- df_total_precipitation_sum %>%
  filter(name == "total_precipitation_sum_mean",
         month(date) %in% c(6, 7, 8))

# CALCULAR PRECIPITACAO NO INVERNO - JUNHO JULHO E AGOSTO
df_Precip <- df_Precip %>%
  mutate(
    ano = year(date),
    precipitacao_mm = value * 1000
  ) %>%
  group_by(code_muni, ano) %>%
  summarise(
    WRain = sum(precipitacao_mm, na.rm = TRUE),
    n_dias = sum(!is.na(precipitacao_mm)),
    .groups = "drop"
  )

summary(df_Precip)

# salvar base
write.csv(df_Precip, "df_Precip.csv")

# CALCULO DE CDD

# Selecionar variavel correta e converter para milimetros
df_Precip_CDD <- df_total_precipitation_sum %>%
  filter(
    name == "total_precipitation_sum_mean"
  ) %>%
  mutate(
    ano = year(date),
    precipitacao_mm = value * 1000
  ) %>%
  arrange(code_muni, date)

# Calcular o CDD - Maior sequencia de dias secos
df_CDD <- df_Precip_CDD %>%
  group_by(code_muni, ano) %>%
  summarise(
    CDD = {
      seco <- precipitacao_mm < 1
      
      sequencias <- rle(seco)
      
      if (all(!is.na(seco))) {
        max(c(0, sequencias$lengths[sequencias$values]))
      } else {
        NA_real_
      }
    },
    n_dias = sum(!is.na(precipitacao_mm)),
    .groups = "drop"
  )%>%
  filter(code_muni %in% municipios_alvo$code_muni)

# conferir
summary(df_CDD)

df_CDD %>%
  arrange(desc(CDD)) %>%
  select(code_muni, ano, CDD, n_dias) %>%
  head(20)

# CDD Calculado.


# TERCEIRA ESPECIFICACAO - CONSTRUIR R20mm e temperatura media anual (ja calculada)
options(scipen = 999)

head(df_total_precipitation_sum)

# converter para mm e agregar
df_Precip_R20 <- df_total_precipitation_sum %>%
  filter(
    name == "total_precipitation_sum_mean",
    code_muni %in% municipios_alvo$code_muni
  ) %>%
  mutate(
    ano = year(date),
    precipitacao_mm = value * 1000
  ) %>%
  arrange(code_muni, date)

# Calcular R20mm
df_R20mm <- df_Precip_R20 %>%
  group_by(code_muni, ano) %>%
  summarise(
    R20mm = sum(precipitacao_mm >= 20, na.rm = TRUE),
    n_dias = sum(!is.na(precipitacao_mm)),
    .groups = "drop"
  )

# conferir
summary(df_R20mm)

head(df_R20mm)

# Municípios-ano com maior número de dias de chuva intensa
df_R20mm %>%
  arrange(desc(R20mm)) %>%
  select(code_muni, ano, R20mm, n_dias) %>%
  head(20)

# indicador de Very Heavy Rainy Days calculado.
write.csv(df_R20mm, "df_R20mm.csv")


# pRECIPITAÇÃO TEM ALGUNS DADOS PARA 2024
df_total_precipitation_sum %>%
  filter(year(date) == 2024) %>%
  count(date, name)

# 3. TEMPERATURA MÉDIA: 1985–2023
df_temperature_mean <- bind_rows(
  ler_parquet(file.path(caminho, "2m_temperature_mean.parquet")),
  ler_parquet(file.path(caminho_2023, "2023_2m_temperature_mean.parquet"))
) %>%
  filter(
    date >= as.Date("1985-01-01"),
    code_muni %in% as.character(municipios_alvo$code_muni)
  )



unique(df_temperature_mean$name)
head(df_temperature_mean)


# CALCULAR MeanTemp - Temperatura média anual
df_MeanTemp <- df_temperature_mean %>%
  filter(
    name == "2m_temperature_mean_mean"
  ) %>%
  mutate(
    ano = year(date),
    temp_celsius = value - 273.15
  ) %>%
  group_by(code_muni, ano) %>%
  summarise(
    MeanTemp = mean(temp_celsius, na.rm = TRUE),
    n_dias = sum(!is.na(temp_celsius)),
    .groups = "drop"
  )

# conferir
df_MeanTemp %>%
  arrange(desc(MeanTemp)) %>%
  select(code_muni, ano, MeanTemp, n_dias) %>%
  head(20)

# JUNTAR DFs
CDD_Mean_Temp <- df_CDD %>%
  select(code_muni, ano, CDD) %>%
  left_join(
    df_MeanTemp %>%
      select(code_muni, ano, MeanTemp),
    by = c("code_muni", "ano")
  )

# SALVAR DF
write.csv(CDD_Mean_Temp, "CDD_Mean_Temp.csv")


# CALCULAR MEDIAS MOVEIS PARA CONSTRUIR VARIAVEIS
head(CDD_Mean_Temp)
head(df_Precip)
head(df_R20mm)
head(FROST_DAYS)

library(slider)
library(dplyr)
library(tidyr)

# FUNCAO
calcular_media_movel <- function(base, variavel) {
  
  base %>%
    filter(ano >= 2018, ano <= 2023) %>%
    group_by(code_muni) %>%
    complete(ano = 2018:2023) %>%
    arrange(ano) %>%
    mutate(
      media_5anos = slide_index_dbl(
        .x = .data[[variavel]],
        .i = ano,
        .f = ~ {
          if (length(.x) == 5 && all(!is.na(.x))) {
            mean(.x)
          } else {
            NA_real_
          }
        },
        .before = 4,
        .complete = TRUE
      ),
      ano_referencia = ano + 1
    ) %>%
    ungroup() %>%
    filter(
      ano_referencia %in% c(2023, 2024),
      !is.na(media_5anos)
    ) %>%
    select(code_muni, ano_referencia, media_5anos)
}

# CALCULAR MEDIAS MOVEIS DOS INDICADORES
# FD - Frost Days
FD_5anos <- calcular_media_movel(
  FROST_DAYS, "FD"
) %>%
  rename(FD_5anos = media_5anos)

# WRain - Precipitação de inverno
WRain_5anos <- calcular_media_movel(
  df_Precip %>%
    filter(substr(code_muni, 1, 1) == "4"),
  "WRain"
) %>%
  rename(WRain_5anos = media_5anos)

# Juntar
CLIMA_FD <- FD_5anos %>%
  left_join(
    WRain_5anos,
    by = c("code_muni", "ano_referencia")
  )

write.csv(CLIMA_FD, "CLIMA_FD.csv")

# Estiagens
CDD_5anos <- calcular_media_movel(
  CDD_Mean_Temp, "CDD"
) %>%
  rename(CDD_5anos = media_5anos)

MeanTemp_5anos <- calcular_media_movel(
  CDD_Mean_Temp, "MeanTemp"
) %>%
  rename(MeanTemp_5anos = media_5anos)

CLIMA_CDD <- CDD_5anos %>%
  left_join(
    MeanTemp_5anos,
    by = c("code_muni", "ano_referencia")
  )

write.csv(CLIMA_CDD, "CLIMA_CDD.csv")

# Chuvas intensas
R20mm_5anos <- calcular_media_movel(
  df_R20mm, "R20mm"
) %>%
  rename(R20mm_5anos = media_5anos)

CLIMA_R20mm <- R20mm_5anos %>%
  left_join(
    MeanTemp_5anos,
    by = c("code_muni", "ano_referencia")
  )

write.csv(CLIMA_R20mm, "CLIMA_R20mm.csv")

# Conferir os resultados
# Quantidade de observações por ano de referência
CLIMA_FD %>% count(ano_referencia)
CLIMA_CDD %>% count(ano_referencia)
CLIMA_R20mm %>% count(ano_referencia)






