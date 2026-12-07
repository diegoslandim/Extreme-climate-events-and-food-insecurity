


# VERSAO CORRIGIDA DOS DADOS CLIMATICOS - ESCRITA EM 27/11
library(arrow)
library(dplyr)
library(lubridate)
library(tidyr)
library(slider)

options(scipen = 999)

caminho <- "C:/Users/IPPDS/Desktop/Diego/2026/Artigo_Lorena/Dados.Saldanha"
caminho_2023 <- file.path(caminho, "dados.2023")

ler_parquet <- function(arquivo) {
  read_parquet(arquivo) %>%
    mutate(
      date = as.Date(date),
      code_muni = as.character(code_muni)
    ) %>%
    # Garantir apenas anos completos (1985 a 2023)
    filter(date >= as.Date("1985-01-01"), date <= as.Date("2023-12-31"))
}

# ==============================================================================
# 1. TEMPERATURA MÍNIMA (1985–2023) -> FD (Frost Days: TN < 0°C)
# ==============================================================================
df_FD <- bind_rows(
  ler_parquet(file.path(caminho, "2m_temperature_min.parquet")),
  ler_parquet(file.path(caminho_2023, "2023_2m_temperature_min.parquet"))
) %>%
  filter(name == "2m_temperature_min_min") %>%
  mutate(
    ano = year(date),
    tn_celsius = value - 273.15
  ) %>%
  group_by(code_muni, ano) %>%
  summarise(
    FD = sum(tn_celsius < 0, na.rm = TRUE),
    .groups = "drop"
  )

# ==============================================================================
# 2. PRECIPITAÇÃO DIÁRIA (1985–2023) -> Prec_anual, CDD, Rn1mm, R20mm, WRain
# ==============================================================================
df_Prec_diaria <- bind_rows(
  ler_parquet(file.path(caminho, "total_precipitation_sum.parquet")),
  ler_parquet(file.path(caminho_2023, "2023_total_precipitation_sum.parquet"))
) %>%
  filter(name == "total_precipitation_sum_mean") %>%
  mutate(
    ano = year(date),
    mes = month(date),
    prec_mm = value * 1000
  ) %>%
  arrange(code_muni, date)

df_Prec_anual <- df_Prec_diaria %>%
  group_by(code_muni, ano) %>%
  summarise(
    # Precipitação total acumulada no ano (mm)
    Prec_anual = sum(prec_mm, na.rm = TRUE),
    
    # Precipitação de inverno (Jun-Jul-Ago)
    WRain = sum(prec_mm[mes %in% c(6, 7, 8)], na.rm = TRUE),
    
    # Rn1mm: Número total de dias secos no ano (PR < 1.0 mm)
    Rn1mm = sum(prec_mm < 1, na.rm = TRUE),
    
    # R20mm: Dias com chuva muito intensa (PR >= 20 mm)
    R20mm = sum(prec_mm >= 20, na.rm = TRUE),
    
    # CDD: Máximo de dias secos consecutivos (PR < 1.0 mm)
    CDD = {
      seco <- prec_mm < 1
      seq_rle <- rle(seco)
      if (all(!is.na(seco))) max(c(0, seq_rle$lengths[seq_rle$values])) else NA_real_
    },
    .groups = "drop"
  )

# ==============================================================================
# 3. TEMPERATURA MÉDIA (1985–2023) -> MeanTemp
# ==============================================================================
df_Temp_anual <- bind_rows(
  ler_parquet(file.path(caminho, "2m_temperature_mean.parquet")),
  ler_parquet(file.path(caminho_2023, "2023_2m_temperature_mean.parquet"))
) %>%
  filter(name == "2m_temperature_mean_mean") %>%
  mutate(
    ano = year(date),
    temp_celsius = value - 273.15
  ) %>%
  group_by(code_muni, ano) %>%
  summarise(
    MeanTemp = mean(temp_celsius, na.rm = TRUE),
    .groups = "drop"
  )

# ==============================================================================
# 4. CONSOLIDAR PAINEL MUNICIPAL ANUAL (1985–2023)
# ==============================================================================
painel_muni <- df_Prec_anual %>%
  left_join(df_Temp_anual, by = c("code_muni", "ano")) %>%
  left_join(df_FD, by = c("code_muni", "ano")) %>%
  mutate(uf = substr(code_muni, 1, 2))

# ==============================================================================
# 5. CONSTRUIR INDICADORES PARA PNAD 2023 E 2024 (IGUAL AO ARTIGO DE REFERÊNCIA)
# ==============================================================================
# A) Longo prazo (1985 até ano t-1):
#    - Para PNAD 2023: média 1985–2022
#    - Para PNAD 2024: média 1985–2023
lp_2023 <- painel_muni %>%
  filter(ano >= 1985, ano <= 2022) %>%
  group_by(code_muni, uf) %>%
  summarise(
    Temp_LP = mean(MeanTemp, na.rm = TRUE),
    Prec_LP = mean(Prec_anual, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(ano_pnad = "2023")

lp_2024 <- painel_muni %>%
  filter(ano >= 1985, ano <= 2023) %>%
  group_by(code_muni, uf) %>%
  summarise(
    Temp_LP = mean(MeanTemp, na.rm = TRUE),
    Prec_LP = mean(Prec_anual, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(ano_pnad = "2024")

base_LP <- bind_rows(lp_2023, lp_2024)

# B) Curto prazo (ano t-1: 2022 para PNAD 2023; 2023 para PNAD 2024)
#    + Média móvel de 5 anos (t-5 a t-1) como especificação alternativa
base_extremos <- painel_muni %>%
  arrange(code_muni, ano) %>%
  group_by(code_muni) %>%
  mutate(
    FD_5anos    = slide_dbl(FD, mean, .before = 4, .complete = TRUE),
    CDD_5anos   = slide_dbl(CDD, mean, .before = 4, .complete = TRUE),
    Rn1mm_5anos = slide_dbl(Rn1mm, mean, .before = 4, .complete = TRUE),
    R20mm_5anos = slide_dbl(R20mm, mean, .before = 4, .complete = TRUE),
    WRain_5anos = slide_dbl(WRain, mean, .before = 4, .complete = TRUE),
    ano_pnad    = as.character(ano + 1)
  ) %>%
  ungroup() %>%
  filter(ano_pnad %in% c("2023", "2024")) %>%
  select(
    code_muni, uf, ano_pnad,
    # Extremos em t-1 (padrão exato do artigo de referência)
    FD, CDD, Rn1mm, R20mm, WRain,
    # Médias móveis de 5 anos (sua especificação anterior)
    FD_5anos, CDD_5anos, Rn1mm_5anos, R20mm_5anos, WRain_5anos
  )

# Juntar Longo Prazo + Extremos no nível municipal
clima_muni_completo <- base_LP %>%
  left_join(base_extremos, by = c("code_muni", "uf", "ano_pnad"))

# ==============================================================================
# 6. AGREGAR POR UF E ANO (54 LINHAS: 27 UFs x 2 ANOS - INCLUINDO BRASÍLIA/DF)
# ==============================================================================
clima_uf_final <- clima_muni_completo %>%
  group_by(ano = ano_pnad, uf) %>%
  summarise(
    Temp_LP     = mean(Temp_LP, na.rm = TRUE),
    Prec_LP     = mean(Prec_LP, na.rm = TRUE),
    # Conforme o artigo, FD aplica-se aos estados do Sul ("41", "42", "43")
    FD          = if_else(first(uf) %in% c("41", "42", "43"), mean(FD, na.rm = TRUE), 0),
    CDD         = mean(CDD, na.rm = TRUE),
    Rn1mm       = mean(Rn1mm, na.rm = TRUE),
    R20mm       = mean(R20mm, na.rm = TRUE),
    WRain       = mean(WRain, na.rm = TRUE),
    FD_5anos    = if_else(first(uf) %in% c("41", "42", "43"), mean(FD_5anos, na.rm = TRUE), 0),
    CDD_5anos   = mean(CDD_5anos, na.rm = TRUE),
    Rn1mm_5anos = mean(Rn1mm_5anos, na.rm = TRUE),
    R20mm_5anos = mean(R20mm_5anos, na.rm = TRUE),
    WRain_5anos = mean(WRain_5anos, na.rm = TRUE),
    .groups = "drop"
  )

# Conferir resultado (54 linhas = 27 UFs x 2 anos)
print(nrow(clima_uf_final))
summary(clima_uf_final)

# salvar est descritivas
capture.output(
  summary(clima_uf_final),
  file = file.path(caminho, "summary_clima_uf_2023_2024.txt")
)

# Salvar base climática pronta para cruzar com a PNAD Contínua
write_parquet(clima_uf_final, file.path(caminho, "clima_uf_2023_2024.parquet"))



# ==============================================================================
# DOCUMENTAÇÃO DAS BASES DO PROJETO (CLIMA + PNAD CONTÍNUA 2023–2024)
# ==============================================================================
#
# 1. clima_uf_2023_2024.parquet (Caminho: Dados.Saldanha/clima_uf_2023_2024.parquet)
#    - Unidade de análise: Unidade da Federação (uf) x Ano da PNAD (ano)
#    - Dimensão: 54 observações (27 UFs, incluindo DF x 2 anos: 2023 e 2024) | 14 colunas
#    - Chaves de cruzamento: ano (character: "2023", "2024") e uf (character: "11" a "53")
#    - Fonte: Dados diários ERA5-Land / Saldanha et al. (1985–2023), todos os 5.570 municípios
#    - Variáveis:
#        * Temp_LP     : Temperatura média anual de longo prazo (°C) — média 1985–(t-1)
#        * Prec_LP     : Precipitação acumulada anual de longo prazo (mm) — média 1985–(t-1)
#        * FD          : Dias de geada (TN < 0°C) no ano t-1 (apenas Sul: UFs 41, 42, 43; 0 nas demais)
#        * CDD         : Máximo de dias secos consecutivos (PR < 1 mm) no ano t-1
#        * Rn1mm       : Número total de dias secos (PR < 1 mm) no ano t-1
#        * R20mm       : Dias com chuva muito intensa (PR >= 20 mm) no ano t-1
#        * WRain       : Precipitação acumulada no inverno (Jun–Ago, mm) no ano t-1
#        * *_5anos     : Versões em média móvel de 5 anos (t-5 a t-1) para análise de robustez
#
# 2. base_domicilios_RM_RIDE.parquet (Caminho: dados_pnadc/bases_processadas/)
#    - Unidade de análise: Domicílio (chaves: ano, upa, num_domicilio, painel)
#    - Dimensão: 111.781 domicílios (55.595 em 2023 + 56.186 em 2024) nas 21 RMs/RIDEs
#    - Nota: Recorte restrito às 21 RMs/RIDEs do IBGE (exclui DF e municípios do interior).
#    - Próximo passo recomendado: Gerar versão Brasil completo (sem filtro de RM) para cruzar
#      com clima_uf_2023_2024.parquet via by = c("ano", "uf") (~340 mil domicílios, urbano + rural).
#
# 3. base_individuos_RM_RIDE.parquet (Caminho: dados_pnadc/bases_processadas/)
#    - Unidade de análise: Morador no domicílio nas 21 RMs/RIDEs (4º tri 2023 e 2024)
#    - Contém flag 'morador_familia' (exclui pensionistas e empregados domésticos).
# ==============================================================================

# salvar estatisticas descritivas de forma um pouco mais organizada

library(dplyr)
library(tidyr)

tabela_descritiva_clima <- clima_uf_final |>
  summarise(
    across(
      where(is.numeric),
      list(
        media   = ~ mean(.x, na.rm = TRUE),
        dp      = ~ sd(.x, na.rm = TRUE),
        min     = ~ min(.x, na.rm = TRUE),
        mediana = ~ median(.x, na.rm = TRUE),
        max     = ~ max(.x, na.rm = TRUE)
      ),
      .names = "{.col}__{.fn}"
    )
  ) |>
  pivot_longer(
    everything(),
    names_to = c("variavel", "estatistica"),
    names_sep = "__"
  ) |>
  pivot_wider(names_from = estatistica, values_from = value)

write.csv2(
  tabela_descritiva_clima,
  file = file.path(caminho, "descritivas_clima_uf_2023_2024.csv"),
  row.names = FALSE
)

# AGORA SIM, ESTATISTICAS DESCRITIVAS DOS DADOS CLIMATICOS SALVAS.
# OK. AQUI TERMINA O TRABALHO COM A BASE CLIMÁTICA.

# VAMOS PARA A BASE DA PNAD.

# juntar com base da PNAD e tratar corretamente sem o filtro de regiao metropolitana
library(tidyverse)
library(arrow)
library(survey)

# ==============================================================================
# 1. CARREGAR BASES (PNAD BRASIL COMPLETO + CLIMA POR UF)
# ==============================================================================
caminho_clima <- "C:/Users/IPPDS/Desktop/Diego/2026/Artigo_Lorena/Dados.Saldanha"
clima_uf <- read_parquet(file.path(caminho_clima, "clima_uf_2023_2024.parquet"))

# Se você já salvou a base selecionada completa (antes do filtro de RM), carregue-a;
# caso contrário, carregue os microdados brutos da PNAD 2023 e 2024 e rode o bloco abaixo:
# base_pnad_bruta <- read_parquet("dados_pnadc/bases_processadas/pnadc_2023_2024_bruta.parquet")

library(tidyverse)
library(arrow)
library(survey)

# ==============================================================================
# 1. CONSTRUIR BASE DOMICILIAR BRASIL COMPLETO (27 UFs - URBANO E RURAL)
# ==============================================================================
base_domicilios_brasil <- base_selecionada |>
  # Excluir pensionistas, empregados domésticos e parentes do empregado doméstico
  # (V2005 / condicao_morador: 01 a 16 = moradores da família; 17, 18, 19 = agregados)
  filter(!condicao_morador %in% c("17", "18", "19")) |>
  group_by(ano, upa, estrato, num_domicilio, painel) |>
  summarise(
    uf          = first(uf),
    rm_ride     = first(rm_ride),
    tipo_area   = first(tipo_area),
    urbano      = if_else(first(situacao_dom) == "1", 1L, 0L),
    peso_pooled = first(peso_dom) / 2,
    EBIA        = first(seg_alimentar),
    
    # Tamanho da família e crianças (< 12 anos)
    qtd_moradores_fam = n(),
    n_criancas        = sum(idade < 12, na.rm = TRUE),
    
    # Renda domiciliar per capita (rendimento habitual de todos os trabalhos)
    rend_dom_total     = sum(rend_hab_todos, na.rm = TRUE),
    rend_dom_pc        = rend_dom_total / qtd_moradores_fam,
    sem_renda_trabalho = if_else(rend_dom_total == 0, 1L, 0L),
    ln_rend_dom_pc     = if_else(rend_dom_pc > 0, log(rend_dom_pc), 0),
    
    # Características da pessoa responsável pelo domicílio (condicao_morador == "01")
    mulher_resp       = if_else(first(sexo[condicao_morador == "01"]) == "2", 1L, 0L),
    idade_resp        = first(idade[condicao_morador == "01"]),
    raca_resp_raw     = first(raca[condicao_morador == "01"]),
    escolaridade_resp = first(escolaridade[condicao_morador == "01"]),
    .groups = "drop"
  ) |>
  mutate(
    ano = as.character(ano),
    uf  = as.character(uf),
    raca_resp_agrup = case_when(
      raca_resp_raw == "1" ~ "Branca",
      raca_resp_raw %in% c("2", "4") ~ "Negra",
      raca_resp_raw %in% c("3", "5") ~ "Amarela/Indígena",
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(EBIA), EBIA %in% c("1", "2", "3", "4"))

# Salvar a base domiciliar nacional
write_parquet(
  base_domicilios_brasil,
  "dados_pnadc/bases_processadas/base_domicilios_BRASIL.parquet"
)

# Conferir total de domicílios por ano e nível da EBIA
table(base_domicilios_brasil$ano, base_domicilios_brasil$EBIA)

# O QUE FOI FEITO AQUI EM CIMA:
# Remove pessoas que não pertencem à família principal (pensionistas, empregados domésticos e seus parentes, códigos 17, 18 e 19.
# Agrupa os registros pelos identificadores únicos de cada domicílio por ano (ano, upa, estrato, num_domicilio, painel) e calcula IDENTIFICAÇÃO DA AMOSTRAExtrai UF, região metropolitana, área urbana/rural, o nível de segurança alimentar (EBIA) e ajusta o peso amostral para dados empilhados (peso_dom / 2), COMPOSIÇÃO FAMILIAR E RENDA, PERFIL DO RESPONSAVEL. 
# POR FIM, FAZ UMA LIMPEZA EXPORTA E CONFERE.

# ==============================================================================
# 2. CRUZAR COM O CLIMA POR UF E ESTIMAR O PROBIT ORDENADO (BRASIL COMPLETO)
# ==============================================================================
caminho_clima <- "C:/Users/IPPDS/Desktop/Diego/2026/Artigo_Lorena/Dados.Saldanha"
clima_uf <- read_parquet(file.path(caminho_clima, "clima_uf_2023_2024.parquet"))

base_final_br <- base_domicilios_brasil |>
  left_join(clima_uf, by = c("ano", "uf"))

# Conferência obrigatória: deve retornar 0 NAs para todas as variáveis climáticas
base_final_br |>
  summarise(
    total_domicilios = n(),
    na_Temp  = sum(is.na(Temp_LP)),
    na_Prec  = sum(is.na(Prec_LP)),
    na_CDD   = sum(is.na(CDD)),
    na_Rn1mm = sum(is.na(Rn1mm)),
    na_R20mm = sum(is.na(R20mm))
  )

# Preparar variáveis do modelo
base_modelo_br <- base_final_br |>
  mutate(
    EBIA_ord = factor(
      EBIA,
      levels = c("1", "2", "3", "4"),
      labels = c("Seguranca", "Leve", "Moderada", "Grave"),
      ordered = TRUE
    ),
    esc_resp_agrup = case_when(
      is.na(escolaridade_resp) | escolaridade_resp %in% c("01", "02", "03") ~ "1_Sem_instrucao_ou_Inic",
      escolaridade_resp %in% c("04", "05", "06", "07", "08") ~ "2_Fundamental",
      escolaridade_resp %in% c("09", "10", "11") ~ "3_Medio",
      escolaridade_resp %in% c("12", "13", "14", "15") ~ "4_Superior",
      TRUE ~ "1_Sem_instrucao_ou_Inic"
    ),
    esc_resp_agrup  = relevel(factor(esc_resp_agrup), ref = "4_Superior"),
    raca_resp_agrup = relevel(factor(raca_resp_agrup), ref = "Branca"),
    
    # Macrorregião (Sul como referência, igual ao artigo de referência)
    regiao = case_when(
      substr(uf, 1, 1) == "1" ~ "Norte",
      substr(uf, 1, 1) == "2" ~ "Nordeste",
      substr(uf, 1, 1) == "3" ~ "Sudeste",
      substr(uf, 1, 1) == "4" ~ "Sul",
      substr(uf, 1, 1) == "5" ~ "Centro_Oeste"
    ),
    regiao     = relevel(factor(regiao), ref = "Sul"),
    ano_factor = factor(ano),
    idade_dec  = idade_resp / 10,
    Prec_LP_100mm = Prec_LP / 100
  ) |>
  filter(
    is.finite(Temp_LP), is.finite(Prec_LP_100mm),
    is.finite(CDD), is.finite(Rn1mm), is.finite(R20mm), is.finite(FD),
    is.finite(ln_rend_dom_pc), is.finite(idade_dec),
    is.finite(peso_pooled), peso_pooled > 0
  )

# Configurar desenho amostral complexo da PNAD Contínua
options(survey.lonely.psu = "adjust")

plano_br <- svydesign(
  ids = ~upa,
  strata = ~estrato,
  weights = ~peso_pooled,
  data = base_modelo_br,
  nest = TRUE
)

# O QUE FOI FEITO ACIMA:
# O código realiza o cruzamento entre os microdados domiciliares da PNAD Contínua (2023–2024) e os indicadores climáticos estaduais do ERA5-Land (clima_uf_2023_2024.parquet), recodificando a EBIA como variável ordinal e padronizando os controles socioeconômicos e espaciais (base_modelo_br). 
# Em seguida, estrutura o desenho amostral complexo da pesquisa (svydesign) com estratificação, unidades primárias de amostragem (upa) e pesos empilhados (peso_pooled) para viabilizar as estimações econométricas.
 

# VAMOS PARA AS ESTIMAÇÕES.

# ==============================================================================
# ESTIMAÇÕES FINAIS DO ARTIGO
# 1. Três especificações separadas (Geadas/Sul, Estiagem, Chuvas Extremas)
#    via Probit Ordenado Amostral (svyolr), sem bad controls.
# 2. Testes de robustez: (i) Logit Ordenado; (ii) Inclusão gradual de renda
#    (mecanismo de transmissão); (iii) Janela de 5 anos; (iv) Cluster por UF.
# ==============================================================================
library(tidyverse)
library(survey)

# Garantir WRain e escalonamento de 100mm no plano amostral
if (!"WRain" %in% names(base_modelo_br)) {
  base_modelo_br <- base_modelo_br |>
    left_join(clima_uf |> select(ano, uf, WRain), by = c("ano", "uf"))
}

plano_br <- svydesign(
  ids     = ~upa,
  strata  = ~estrato,
  weights = ~peso_pooled,
  data    = base_modelo_br |> mutate(WRain_100mm = WRain / 100),
  nest    = TRUE
)

plano_sul    <- subset(plano_br, regiao == "Sul")
plano_urbano <- subset(plano_br, urbano == 1)
plano_rural  <- subset(plano_br, urbano == 0)

# Função única para extrair Beta, EP, p-valor e AMEs em p.p. (Probit e Logit)
resumir_especificacao <- function(modelo, nome_modelo) {
  ct <- coef(summary(modelo))
  p_val <- pnorm(abs(ct[, "t value"]), lower.tail = FALSE) * 2
  
  betas <- modelo$coefficients
  zetas <- modelo$zeta
  dados_fit <- model.frame(modelo)
  X  <- model.matrix(formula(modelo), data = dados_fit)[, names(betas), drop = FALSE]
  xb <- as.vector(X %*% betas)
  w  <- model.weights(dados_fit)
  
  dens_fn <- if (modelo$method == "logistic") dlogis else dnorm
  
  f1 <- weighted.mean(dens_fn(zetas[1] - xb), w)
  f2 <- weighted.mean(dens_fn(zetas[2] - xb), w)
  f3 <- weighted.mean(dens_fn(zetas[3] - xb), w)
  
  tibble(
    Modelo        = nome_modelo,
    Variavel      = names(betas),
    Beta          = round(betas, 4),
    Std_Error     = round(ct[names(betas), "Std. Error"], 4),
    p_value       = round(p_val[names(betas)], 4),
    AME_Seguranca = round(-f1 * betas * 100, 3),
    AME_Leve      = round((f1 - f2) * betas * 100, 3),
    AME_Moderada  = round((f2 - f3) * betas * 100, 3),
    AME_Grave     = round(f3 * betas * 100, 3)
  )
}

# ==============================================================================
# 1. TRÊS ESPECIFICAÇÕES PRINCIPAIS (SEM BAD CONTROLS)
# ==============================================================================
# Especificação 1: Geadas (FD + WRain_100mm) — Região Sul (Total e Rural)
mod_esp1_sul <- svyolr(
  EBIA_ord ~ FD + WRain_100mm + mulher_resp + idade_dec + I(idade_dec^2) +
    raca_resp_agrup + esc_resp_agrup + n_criancas + qtd_moradores_fam +
    urbano + ano_factor,
  design = plano_sul, method = "probit"
)

mod_esp1_sul_rural <- svyolr(
  EBIA_ord ~ FD + WRain_100mm + mulher_resp + idade_dec + I(idade_dec^2) +
    raca_resp_agrup + esc_resp_agrup + n_criancas + qtd_moradores_fam +
    ano_factor,
  design = subset(plano_sul, urbano == 0), method = "probit"
)

# Especificação 2: Estiagem (CDD + Temp_LP) — Brasil e Rural
mod_esp2_br <- svyolr(
  EBIA_ord ~ CDD + Temp_LP + mulher_resp + idade_dec + I(idade_dec^2) +
    raca_resp_agrup + esc_resp_agrup + n_criancas + qtd_moradores_fam +
    urbano + regiao + ano_factor,
  design = plano_br, method = "probit"
)

mod_esp2_rur <- svyolr(
  EBIA_ord ~ CDD + Temp_LP + mulher_resp + idade_dec + I(idade_dec^2) +
    raca_resp_agrup + esc_resp_agrup + n_criancas + qtd_moradores_fam +
    regiao + ano_factor,
  design = plano_rural, method = "probit"
)

# Especificação 3: Chuvas Extremas (R20mm + Temp_LP) — Brasil e Rural
mod_esp3_br <- svyolr(
  EBIA_ord ~ R20mm + Temp_LP + mulher_resp + idade_dec + I(idade_dec^2) +
    raca_resp_agrup + esc_resp_agrup + n_criancas + qtd_moradores_fam +
    urbano + regiao + ano_factor,
  design = plano_br, method = "probit"
)

mod_esp3_rur <- svyolr(
  EBIA_ord ~ R20mm + Temp_LP + mulher_resp + idade_dec + I(idade_dec^2) +
    raca_resp_agrup + esc_resp_agrup + n_criancas + qtd_moradores_fam +
    regiao + ano_factor,
  design = plano_rural, method = "probit"
)

# ==============================================================================
# 2. TESTES DE ROBUSTEZ (LOGIT ORDENADO, CANAL DE RENDA, 5 ANOS E CLUSTER UF)
# ==============================================================================
# (i) Logit Ordenado (Especificação 3 Rural)
mod_rob_ologit_rur <- svyolr(
  EBIA_ord ~ R20mm + Temp_LP + mulher_resp + idade_dec + I(idade_dec^2) +
    raca_resp_agrup + esc_resp_agrup + n_criancas + qtd_moradores_fam +
    regiao + ano_factor,
  design = plano_rural, method = "logistic"
)

# (ii) Inclusão de Renda (Canal de transmissão / Bad Control check)
mod_rob_renda_rur <- svyolr(
  EBIA_ord ~ R20mm + Temp_LP + ln_rend_dom_pc + sem_renda_trabalho +
    mulher_resp + idade_dec + I(idade_dec^2) + raca_resp_agrup + esc_resp_agrup +
    n_criancas + qtd_moradores_fam + regiao + ano_factor,
  design = plano_rural, method = "probit"
)

# (iii) Janela de 5 anos (R20mm_5anos + Temp_LP, sem bad controls)
mod_rob_5a_rur <- svyolr(
  EBIA_ord ~ R20mm_5anos + Temp_LP + mulher_resp + idade_dec + I(idade_dec^2) +
    raca_resp_agrup + esc_resp_agrup + n_criancas + qtd_moradores_fam +
    regiao + ano_factor,
  design = plano_rural, method = "probit"
)

# Consolidar e exportar tabela final
tab_final_especificacoes <- bind_rows(
  resumir_especificacao(mod_esp1_sul,       "Esp1_Geada_Sul_Total")      |> slice(1:2),
  resumir_especificacao(mod_esp1_sul_rural, "Esp1_Geada_Sul_Rural")      |> slice(1:2),
  resumir_especificacao(mod_esp2_br,        "Esp2_Seca_Brasil")          |> slice(1:2),
  resumir_especificacao(mod_esp2_rur,       "Esp2_Seca_Rural")           |> slice(1:2),
  resumir_especificacao(mod_esp3_br,        "Esp3_Chuva_Brasil")         |> slice(1:2),
  resumir_especificacao(mod_esp3_rur,       "Esp3_Chuva_Rural")          |> slice(1:2),
  resumir_especificacao(mod_rob_ologit_rur, "Rob1_OLogit_Chuva_Rural")   |> slice(1:2),
  resumir_especificacao(mod_rob_renda_rur,  "Rob2_ComRenda_Chuva_Rural") |> slice(1:2),
  resumir_especificacao(mod_rob_5a_rur,     "Rob3_5anos_Chuva_Rural")    |> slice(1:2)
)

print(tab_final_especificacoes, n = 20, width = Inf)
write.csv2(tab_final_especificacoes, "tabela_Final_3Especificacoes_e_Robustez.csv", row.names = FALSE)

# (iv) Checagem de robustez com erros-padrão clusterizados por UF (27 clusters)
plano_rural_cluster_uf <- svydesign(
  ids     = ~uf,
  weights = ~peso_pooled,
  data    = subset(base_modelo_br, urbano == 0)
)

mod_rural_5a_cluster_uf <- svyolr(
  EBIA_ord ~ R20mm_5anos + Temp_LP + mulher_resp + idade_dec + I(idade_dec^2) +
    raca_resp_agrup + esc_resp_agrup + n_criancas + qtd_moradores_fam +
    regiao + ano_factor,
  design = plano_rural_cluster_uf, method = "probit"
)

ct_uf <- coef(summary(mod_rural_5a_cluster_uf))
p_uf  <- pnorm(abs(ct_uf[, "t value"]), lower.tail = FALSE) * 2
print(round(cbind(ct_uf[1:2, ], "p_cluster_UF" = p_uf[1:2]), 4))


# Opcional: salvar todos os coeficientes (clima + controles) das 3 especificações principais
tab_controles_completos <- bind_rows(
  resumir_especificacao(mod_esp1_sul, "Esp1_Geada_Sul_Total"),
  resumir_especificacao(mod_esp2_br,  "Esp2_Seca_Brasil"),
  resumir_especificacao(mod_esp3_br,  "Esp3_Chuva_Brasil"),
  resumir_especificacao(mod_esp3_rur, "Esp3_Chuva_Rural")
)

print(tab_controles_completos, n = 100, width = Inf)
write.csv2(tab_controles_completos, "tabela_Completa_Com_Controles.csv", row.names = FALSE)

# fim. 

# ==============================================================================
# GERAÇÃO DAS TABELAS DO ARTIGO 
# ==============================================================================

# ==============================================================================
# EXPORTAÇÃO DAS TABELAS ACADÊMICAS DIRETAMENTE PARA WORD (.DOCX)
# ==============================================================================
# Instale caso ainda não tenha: install.packages(c("flextable", "officer"))

#install.packages("flextable")
#install.packages("officer")

library(tidyverse)
library(flextable)
library(officer)

# 1. Função auxiliar para formatar coeficiente + estrelas e (erro-padrão)
fmt_celula <- function(beta, se, p) {
  est <- case_when(
    is.na(p) ~ "",
    p < 0.01 ~ "***",
    p < 0.05 ~ "**",
    p < 0.10 ~ "*",
    TRUE     ~ ""
  )
  sprintf("%.4f%s\n(%.4f)", beta, est, se)
}

# Extrair métricas rápidas de cada modelo estimado
extrair_col <- function(mod, vars) {
  ct <- coef(summary(mod))
  p  <- pnorm(abs(ct[, "t value"]), lower.tail = FALSE) * 2
  out <- setNames(rep("—", length(vars)), vars)
  for (v in intersect(vars, names(mod$coefficients))) {
    out[v] <- fmt_celula(mod$coefficients[v], ct[v, "Std. Error"], p[v])
  }
  out
}

# ==============================================================================
# MONTAR TABELA 1: TRÊS ESPECIFICAÇÕES PRINCIPAIS (PROBIT ORDENADO AMOSTRAL)
# ==============================================================================
vars_t1 <- c("FD", "WRain_100mm", "CDD", "R20mm", "Temp_LP")
nomes_t1 <- c(
  "Dias de geada (FD)",
  "Precipitação de inverno (WRain, 100 mm)",
  "Dias secos consecutivos (CDD)",
  "Dias com chuva extrema >= 20 mm (R20mm)",
  "Temperatura de longo prazo (Temp_LP)"
)

df_t1 <- tibble(
  `Variável Climática` = c(
    nomes_t1,
    "Controles socioeconômicos",
    "Renda e transferências",
    "Efeitos fixos de região e ano",
    "Observações (domicílios)"
  ),
  `(1) Sul Total\n[Esp. 1]` = c(
    extrair_col(mod_esp1_sul, vars_t1),
    "Sim", "Não", "Ano", format(nrow(model.frame(mod_esp1_sul)), big.mark = ".")
  ),
  `(2) Sul Rural\n[Esp. 1]` = c(
    extrair_col(mod_esp1_sul_rural, vars_t1),
    "Sim", "Não", "Ano", format(nrow(model.frame(mod_esp1_sul_rural)), big.mark = ".")
  ),
  `(3) Brasil\n[Esp. 2]` = c(
    extrair_col(mod_esp2_br, vars_t1),
    "Sim", "Não", "Sim", format(nrow(model.frame(mod_esp2_br)), big.mark = ".")
  ),
  `(4) Rural\n[Esp. 2]` = c(
    extrair_col(mod_esp2_rur, vars_t1),
    "Sim", "Não", "Sim", format(nrow(model.frame(mod_esp2_rur)), big.mark = ".")
  ),
  `(5) Brasil\n[Esp. 3]` = c(
    extrair_col(mod_esp3_br, vars_t1),
    "Sim", "Não", "Sim", format(nrow(model.frame(mod_esp3_br)), big.mark = ".")
  ),
  `(6) Rural\n[Esp. 3]` = c(
    extrair_col(mod_esp3_rur, vars_t1),
    "Sim", "Não", "Sim", format(nrow(model.frame(mod_esp3_rur)), big.mark = ".")
  )
)

# ==============================================================================
# MONTAR TABELA 2: EFEITOS MARGINAIS MÉDIOS (AMEs EM PONTOS PERCENTUAIS)
# ==============================================================================
df_t2 <- tab_final_especificacoes |>
  filter(grepl("^Esp", Modelo)) |>
  mutate(
    Modelo = recode(
      Modelo,
      "Esp1_Geada_Sul_Total" = "Esp. 1 — Geadas (Sul Total)",
      "Esp1_Geada_Sul_Rural" = "Esp. 1 — Geadas (Sul Rural)",
      "Esp2_Seca_Brasil"     = "Esp. 2 — Estiagem (Brasil)",
      "Esp2_Seca_Rural"      = "Esp. 2 — Estiagem (Rural)",
      "Esp3_Chuva_Brasil"    = "Esp. 3 — Chuvas Extremas (Brasil)",
      "Esp3_Chuva_Rural"     = "Esp. 3 — Chuvas Extremas (Rural)"
    ),
    Variavel = recode(
      Variavel,
      "FD"          = "Dias de geada (FD)",
      "WRain_100mm" = "Precipitação inverno (100 mm)",
      "CDD"         = "Dias secos consecutivos (CDD)",
      "R20mm"       = "Chuvas extremas (R20mm)",
      "Temp_LP"     = "Temperatura longo prazo"
    ),
    p_fmt = sprintf("%.4f", p_value),
    `Segurança\n(p.p.)` = sprintf("%+.3f", AME_Seguranca),
    `IA Leve\n(p.p.)`   = sprintf("%+.3f", AME_Leve),
    `IA Mod.\n(p.p.)`   = sprintf("%+.3f", AME_Moderada),
    `IA Grave\n(p.p.)`  = sprintf("%+.3f", AME_Grave)
  ) |>
  select(
    Especificação = Modelo,
    Indicador = Variavel,
    `p-valor` = p_fmt,
    `Segurança\n(p.p.)`,
    `IA Leve\n(p.p.)`,
    `IA Mod.\n(p.p.)`,
    `IA Grave\n(p.p.)`
  )

# ==============================================================================
# MONTAR TABELA 3: TESTES DE ROBUSTEZ — CHUVAS EXTREMAS NO MEIO RURAL
# ==============================================================================
vars_t3 <- c("R20mm", "R20mm_5anos", "Temp_LP", "ln_rend_dom_pc", "sem_renda_trabalho")
nomes_t3 <- c(
  "Chuvas extremas anuais (R20mm)",
  "Chuvas extremas 5 anos (R20mm_5anos)",
  "Temperatura de longo prazo (Temp_LP)",
  "Log da renda domiciliar per capita",
  "Domicílio sem renda do trabalho"
)

n_rur <- format(nrow(model.frame(mod_esp3_rur)), big.mark = ".")

df_t3 <- tibble(
  Variável = c(
    nomes_t3,
    "Link funcional",
    "Controles socioeconômicos",
    "Nível de clusterização",
    "Observações (domicílios)"
  ),
  `(1) Base\n(Esp. 3)` = c(extrair_col(mod_esp3_rur, vars_t3), "Probit", "Sim", "UPA", n_rur),
  `(2) Logit\nOrdenado` = c(extrair_col(mod_rob_ologit_rur, vars_t3), "Logit", "Sim", "UPA", n_rur),
  `(3) Canal\nda Renda` = c(extrair_col(mod_rob_renda_rur, vars_t3), "Probit", "Sim", "UPA", n_rur),
  `(4) Janela\n5 Anos`  = c(extrair_col(mod_rob_5a_rur, vars_t3), "Probit", "Sim", "UPA", n_rur),
  `(5) Cluster\npor UF` = c(extrair_col(mod_rural_5a_cluster_uf, vars_t3), "Probit", "Sim", "UF (27)", n_rur)
)

# ==============================================================================
# ESTILIZAÇÃO ACADÊMICA (FLEXTABLE) E EXPORTAÇÃO PARA WORD (.DOCX)
# ==============================================================================
estilizar_tabela <- function(df, n_linhas_coef, nota_rodape) {
  borda_grossa <- fp_border(color = "black", width = 1.2)
  borda_fina   <- fp_border(color = "black", width = 0.6)
  
  ft <- flextable(df) |>
    font(fontname = "Times New Roman", part = "all") |>
    fontsize(size = 9.5, part = "all") |>
    bold(part = "header") |>
    align(j = 1, align = "left", part = "all") |>
    align(j = 2:ncol(df), align = "center", part = "all") |>
    border_remove() |>
    hline_top(border = borda_grossa, part = "header") |>
    hline_bottom(border = borda_fina, part = "header") |>
    hline_bottom(border = borda_grossa, part = "body") |>
    padding(padding.top = 3, padding.bottom = 3, part = "all") |>
    add_footer_lines(values = nota_rodape) |>
    font(fontname = "Times New Roman", part = "footer") |>
    fontsize(size = 8.5, part = "footer") |>
    italic(part = "footer") |>
    autofit()
  
  if (!is.null(n_linhas_coef)) {
    ft <- ft |> hline(i = n_linhas_coef, border = borda_fina, part = "body")
  }
  ft
}

ft1 <- estilizar_tabela(
  df_t1, n_linhas_coef = 5,
  nota_rodape = "Fonte: Elaboração própria com base na PNAD Contínua (2023–2024) e ERA5-Land. Erros-padrão linearizados pelo plano amostral complexo entre parênteses. * p < 0,10; ** p < 0,05; *** p < 0,01."
)

ft2 <- estilizar_tabela(
  df_t2, n_linhas_coef = NULL,
  nota_rodape = "Fonte: Elaboração própria. Valores expressos em pontos percentuais (p.p.) por unidade adicional do indicador climático, calculados a partir dos modelos da Tabela 1."
)

ft3 <- estilizar_tabela(
  df_t3, n_linhas_coef = 5,
  nota_rodape = "Fonte: Elaboração própria com base na PNAD Contínua Rural (2023–2024). Erros-padrão entre parênteses; na coluna (5), os erros-padrão são clusterizados no nível das 27 Unidades da Federação. * p < 0,10; ** p < 0,05; *** p < 0,01."
)

# Criar documento Word e salvar
doc <- read_docx() |>
  body_add_par("Tabela 1 – Impacto dos indicadores climáticos na insegurança alimentar (Probit Ordenado Amostral, 2023–2024)", style = "Normal") |>
  body_add_flextable(ft1) |>
  body_add_par("", style = "Normal") |>
  body_add_par("Tabela 2 – Efeitos Marginais Médios (AMEs) sobre a probabilidade de cada nível da EBIA (em p.p.)", style = "Normal") |>
  body_add_flextable(ft2) |>
  body_add_par("", style = "Normal") |>
  body_add_par("Tabela 3 – Testes de robustez: chuvas extremas e insegurança alimentar no meio rural", style = "Normal") |>
  body_add_flextable(ft3)

print(doc, target = "Tabelas_Artigo_EBIA_Clima.docx")
cat("Arquivo 'Tabelas_Artigo_EBIA_Clima.docx' gerado com sucesso na pasta:\n", getwd(), "\n")





#
# ==============================================================================
# ESTATÍSTICA DESCRITIVA: TABELAS PONDERADAS (.DOCX) E MAPAS COROPLÉTICOS (.PNG)
# ==============================================================================
# Instale caso algum pacote ainda não esteja instalado:
#install.packages(c("tidyverse", "survey", "flextable", "officer", "geobr", "sf", "patchwork"))
# Instala automaticamente caso algum dos dois ainda não esteja instalado
for (pkg in c("flextable", "officer")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

library(flextable)
library(officer)
library(tidyverse)
library(survey)
library(flextable)
library(officer)
library(geobr)
library(sf)
library(patchwork)

# ==============================================================================
# 1. PREPARAR INDICADORES AUXILIARES NO PLANO AMOSTRAL
# ==============================================================================
plano_desc <- update(
  plano_br,
  ebia_seg   = as.numeric(EBIA == "1") * 100,
  ebia_leve  = as.numeric(EBIA == "2") * 100,
  ebia_mod   = as.numeric(EBIA == "3") * 100,
  ebia_grave = as.numeric(EBIA == "4") * 100,
  ebia_total = as.numeric(EBIA %in% c("2", "3", "4")) * 100,
  ebia_mg    = as.numeric(EBIA %in% c("3", "4")) * 100,
  mulher_pct = mulher_resp * 100,
  idade_anos = idade_dec * 10,
  preta_parda = as.numeric(raca_resp_agrup %in% c("Preta", "Parda")) * 100,
  esc_baixa  = as.numeric(esc_resp_agrup %in% c("1_Sem_instrucao_ou_Inic", "2_Fundamental")) * 100,
  esc_sup    = as.numeric(esc_resp_agrup == "4_Superior") * 100,
  sem_trab_pct = sem_renda_trabalho * 100,
  rend_pc    = exp(ln_rend_dom_pc) - 1
)

plano_desc_urb <- subset(plano_desc, urbano == 1)
plano_desc_rur <- subset(plano_desc, urbano == 0)

# Função para calcular média, DP ponderado e teste t de diferença Urbano vs. Rural
calc_linha_desc <- function(var, nome_label, casas = 2, eh_prop = FALSE) {
  f <- as.formula(paste0("~", var))
  
  m_br  <- coef(svymean(f, plano_desc, na.rm = TRUE))
  sd_br <- sqrt(coef(svyvar(f, plano_desc, na.rm = TRUE)))
  
  m_urb  <- coef(svymean(f, plano_desc_urb, na.rm = TRUE))
  sd_urb <- sqrt(coef(svyvar(f, plano_desc_urb, na.rm = TRUE)))
  
  m_rur  <- coef(svymean(f, plano_desc_rur, na.rm = TRUE))
  sd_rur <- sqrt(coef(svyvar(f, plano_desc_rur, na.rm = TRUE)))
  
  tt <- svyttest(as.formula(paste0(var, " ~ urbano")), design = plano_desc)
  diff_val <- m_rur - m_urb
  p_val <- tt$p.value
  est <- case_when(p_val < 0.01 ~ "***", p_val < 0.05 ~ "**", p_val < 0.10 ~ "*", TRUE ~ "")
  
  fmt_str <- paste0("%.", casas, "f")
  
  if (eh_prop) {
    tibble(
      Variável = nome_label,
      Brasil   = sprintf(fmt_str, m_br),
      Urbano   = sprintf(fmt_str, m_urb),
      Rural    = sprintf(fmt_str, m_rur),
      `Dif. (Rural - Urbano)` = paste0(sprintf(paste0("%+.", casas, "f"), diff_val), est)
    )
  } else {
    tibble(
      Variável = nome_label,
      Brasil   = sprintf(paste0(fmt_str, "\n(", fmt_str, ")"), m_br, sd_br),
      Urbano   = sprintf(paste0(fmt_str, "\n(", fmt_str, ")"), m_urb, sd_urb),
      Rural    = sprintf(paste0(fmt_str, "\n(", fmt_str, ")"), m_rur, sd_rur),
      `Dif. (Rural - Urbano)` = paste0(sprintf(paste0("%+.", casas, "f"), diff_val), est)
    )
  }
}

# ==============================================================================
# 2. MONTAR TABELA 1 (BRASIL, URBANO E RURAL)
# ==============================================================================
tab1_desc <- bind_rows(
  tibble(Variável = "Painel A: Condição de Segurança Alimentar — EBIA (%)", Brasil = "", Urbano = "", Rural = "", `Dif. (Rural - Urbano)` = ""),
  calc_linha_desc("ebia_seg",   "  Segurança alimentar", 2, TRUE),
  calc_linha_desc("ebia_leve",  "  Insegurança alimentar leve", 2, TRUE),
  calc_linha_desc("ebia_mod",   "  Insegurança alimentar moderada", 2, TRUE),
  calc_linha_desc("ebia_grave", "  Insegurança alimentar grave", 2, TRUE),
  calc_linha_desc("ebia_total", "  Insegurança alimentar total (leve + mod. + grave)", 2, TRUE),
  
  tibble(Variável = "Painel B: Indicadores Climáticos (Média e Desvio-Padrão)", Brasil = "", Urbano = "", Rural = "", `Dif. (Rural - Urbano)` = ""),
  calc_linha_desc("R20mm",       "  Chuvas extremas anuais — R20mm (dias/ano)", 2),
  calc_linha_desc("R20mm_5anos", "  Chuvas extremas 5 anos — R20mm_5anos (dias/ano)", 2),
  calc_linha_desc("CDD",         "  Dias secos consecutivos — CDD (dias)", 2),
  calc_linha_desc("FD",          "  Dias de geada — FD (dias/ano)", 2),
  calc_linha_desc("WRain",       "  Precipitação de inverno — WRain (mm)", 1),
  calc_linha_desc("Temp_LP",     "  Temperatura de longo prazo — Temp_LP (°C)", 2),
  
  tibble(Variável = "Painel C: Características Socioeconômicas e Demográficas", Brasil = "", Urbano = "", Rural = "", `Dif. (Rural - Urbano)` = ""),
  calc_linha_desc("mulher_pct",        "  Pessoa de referência mulher (%)", 2, TRUE),
  calc_linha_desc("idade_anos",        "  Idade da pessoa de referência (anos)", 1),
  calc_linha_desc("preta_parda",       "  Pessoa de referência preta ou parda (%)", 2, TRUE),
  calc_linha_desc("esc_baixa",         "  Sem instrução ou fundamental (%)", 2, TRUE),
  calc_linha_desc("esc_sup",           "  Ensino superior completo ou incompleto (%)", 2, TRUE),
  calc_linha_desc("n_criancas",        "  Número de crianças no domicílio", 2),
  calc_linha_desc("qtd_moradores_fam", "  Total de moradores no domicílio", 2),
  calc_linha_desc("rend_pc",           "  Renda domiciliar per capita (R$)", 2),
  calc_linha_desc("sem_trab_pct",      "  Domicílios sem renda do trabalho (%)", 2, TRUE),
  
  tibble(
    Variável = "Observações (domicílios na amostra)",
    Brasil   = format(nrow(model.frame(plano_desc)), big.mark = "."),
    Urbano   = format(nrow(model.frame(plano_desc_urb)), big.mark = "."),
    Rural    = format(nrow(model.frame(plano_desc_rur)), big.mark = "."),
    `Dif. (Rural - Urbano)` = "—"
  )
)

# ==============================================================================
# 3. MONTAR TABELA 2 (EVOLUÇÃO 2023 VS. 2024 POR MACRORREGIÃO)
# ==============================================================================
tab2_regiao <- svyby(
  ~ebia_total + ebia_mg + R20mm + CDD + FD,
  by = ~regiao + ano_factor,
  design = plano_desc,
  FUN = svymean,
  na.rm = TRUE
) |>
  as_tibble() |>
  mutate(
    `IA Total (%)`        = sprintf("%.2f", ebia_total),
    `IA Mod./Grave (%)`   = sprintf("%.2f", ebia_mg),
    `R20mm (dias)`        = sprintf("%.1f", R20mm),
    `CDD (dias)`          = sprintf("%.1f", CDD),
    `FD (dias)`           = sprintf("%.2f", FD)
  ) |>
  dplyr::select(Região = regiao, Ano = ano_factor, `IA Total (%)`, `IA Mod./Grave (%)`, `R20mm (dias)`, `CDD (dias)`, `FD (dias)`) |>
  arrange(Região, Ano)

# SALVAR TABELAS MANUALMENTE.

# ==============================================================================
# 5. GERAR MAPAS COROPLÉTICOS POR UF (GEOBR + GGPLOT2 + PATCHWORK)
# ==============================================================================
# Baixar malha oficial dos estados brasileiros
estados_sf <- read_state(year = 2020, showProgress = FALSE) |>
  mutate(uf = as.character(code_state))

# Calcular médias estaduais ponderadas (2023–2024) para Urbano e Rural
ebia_uf_urb <- svyby(~ebia_mg + ebia_total, ~uf, design = plano_desc_urb, svymean, na.rm = TRUE) |>
  as_tibble() |>
  rename(ia_mg_urb = ebia_mg, ia_tot_urb = ebia_total)

ebia_uf_rur <- svyby(~ebia_mg + ebia_total, ~uf, design = plano_desc_rur, svymean, na.rm = TRUE) |>
  as_tibble() |>
  rename(ia_mg_rur = ebia_mg, ia_tot_rur = ebia_total)

clima_uf_media <- clima_uf |>
  filter(ano %in% c(2023, 2024)) |>
  mutate(uf = as.character(uf)) |>
  group_by(uf) |>
  summarise(
    R20mm_med = mean(R20mm, na.rm = TRUE),
    CDD_med   = mean(CDD, na.rm = TRUE),
    FD_med    = mean(FD, na.rm = TRUE),
    .groups   = "drop"
  )

mapa_dados <- estados_sf |>
  left_join(ebia_uf_urb, by = "uf") |>
  left_join(ebia_uf_rur, by = "uf") |>
  left_join(clima_uf_media, by = "uf")

tema_mapa <- theme_void(base_family = "sans") +
  theme(
    plot.title    = element_text(face = "bold", size = 11, hjust = 0.5, margin = margin(b = 5)),
    plot.subtitle = element_text(size = 9, hjust = 0.5, color = "gray30"),
    legend.position = "bottom",
    legend.title  = element_text(size = 8.5, face = "bold"),
    legend.text   = element_text(size = 8),
    plot.margin   = margin(5, 5, 5, 5)
  )

# --- MAPA 1: Assimetria Urbano vs. Rural (Insegurança Alimentar Moderada + Grave) ---
limites_ia <- range(c(mapa_dados$ia_mg_urb, mapa_dados$ia_mg_rur), na.rm = TRUE)

p_ia_urb <- ggplot(mapa_dados) +
  geom_sf(aes(fill = ia_mg_urb), color = "white", linewidth = 0.25) +
  scale_fill_viridis_c(option = "magma", direction = -1, limits = limites_ia, name = "IA Mod./Grave (%)") +
  labs(title = "(A) Domicílios Urbanos") +
  tema_mapa

p_ia_rur <- ggplot(mapa_dados) +
  geom_sf(aes(fill = ia_mg_rur), color = "white", linewidth = 0.25) +
  scale_fill_viridis_c(option = "magma", direction = -1, limits = limites_ia, name = "IA Mod./Grave (%)") +
  labs(title = "(B) Domicílios Rurais") +
  tema_mapa

mapa1_final <- (p_ia_urb + p_ia_rur) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

ggsave("Mapa1_EBIA_Urbano_Rural.png", mapa1_final, width = 10, height = 5.2, dpi = 300, bg = "white")
# O MAPA ACIMA JUNTOU 23 E 24. AGORA VOU FAZER ANO A ANO SEPARADAMENTE.

# ==============================================================================
# MAPA 1 SEPARADO PARA 2023 E 2024 (CORRIGIDO COM dplyr::select)
# ==============================================================================
library(tidyverse)
library(survey)
library(geobr)
library(sf)
library(patchwork)

# Limpar o cache corrompido do geobr
unlink(list.files(tempdir(), pattern = "geobr", full.names = TRUE, recursive = TRUE), recursive = TRUE)
unlink(tools::R_user_dir("geobr", which = "cache"), recursive = TRUE)

# Baixar novamente a malha dos estados brasileiros
estados_sf <- geobr::read_state(year = 2020, showProgress = FALSE, cache = FALSE) |>
  dplyr::mutate(uf = as.character(code_state))


tema_mapa <- ggplot2::theme_void(base_family = "sans") +
  ggplot2::theme(
    plot.title      = ggplot2::element_text(face = "bold", size = 11, hjust = 0.5, margin = ggplot2::margin(b = 5)),
    plot.subtitle   = ggplot2::element_text(size = 9, hjust = 0.5, color = "gray30"),
    legend.position = "bottom",
    legend.title    = ggplot2::element_text(size = 8.5, face = "bold"),
    legend.text     = ggplot2::element_text(size = 8),
    plot.margin     = ggplot2::margin(5, 5, 5, 5)
  )

# 1. Calcular prevalências estaduais ponderadas por UF e Ano (2023 e 2024)
ebia_uf_urb_ano <- survey::svyby(~ebia_mg + ebia_total, ~uf + ano, design = plano_desc_urb, survey::svymean, na.rm = TRUE) |>
  tibble::as_tibble() |>
  dplyr::mutate(uf = as.character(uf)) |>
  dplyr::select(uf, ano, ia_mg_urb = ebia_mg, ia_tot_urb = ebia_total)

ebia_uf_rur_ano <- survey::svyby(~ebia_mg + ebia_total, ~uf + ano, design = plano_desc_rur, survey::svymean, na.rm = TRUE) |>
  tibble::as_tibble() |>
  dplyr::mutate(uf = as.character(uf)) |>
  dplyr::select(uf, ano, ia_mg_rur = ebia_mg, ia_tot_rur = ebia_total)

# 2. Mesclar com a malha espacial para cada ano
mapa_2023 <- estados_sf |>
  dplyr::left_join(ebia_uf_urb_ano |> dplyr::filter(ano == 2023), by = "uf") |>
  dplyr::left_join(ebia_uf_rur_ano |> dplyr::filter(ano == 2023), by = "uf")

mapa_2024 <- estados_sf |>
  dplyr::left_join(ebia_uf_urb_ano |> dplyr::filter(ano == 2024), by = "uf") |>
  dplyr::left_join(ebia_uf_rur_ano |> dplyr::filter(ano == 2024), by = "uf")

# 3. Escala global única (garante que a mesma cor represente o mesmo % em 2023 e 2024)
limites_ia_global <- range(
  c(ebia_uf_urb_ano$ia_mg_urb, ebia_uf_rur_ano$ia_mg_rur),
  na.rm = TRUE
)

# Função auxiliar para criar cada painel
plot_painel_ia <- function(dados_sf, col_var, titulo) {
  ggplot2::ggplot(dados_sf) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data[[col_var]]), color = "white", linewidth = 0.25) +
    ggplot2::scale_fill_viridis_c(
      option    = "magma",
      direction = -1,
      limits    = limites_ia_global,
      name      = "IA Moderada/Grave (%)"
    ) +
    ggplot2::labs(title = titulo) +
    tema_mapa
}

p_urb_23 <- plot_painel_ia(mapa_2023, "ia_mg_urb", "(A) Urbano — 2023")
p_rur_23 <- plot_painel_ia(mapa_2023, "ia_mg_rur", "(B) Rural — 2023")
p_urb_24 <- plot_painel_ia(mapa_2024, "ia_mg_urb", "(C) Urbano — 2024")
p_rur_24 <- plot_painel_ia(mapa_2024, "ia_mg_rur", "(D) Rural — 2024")

# 4A. Exportar painel completo 2x2 (2023 em cima, 2024 embaixo)
mapa1_2x2 <- (p_urb_23 + p_rur_23) / (p_urb_24 + p_rur_24) +
  patchwork::plot_layout(guides = "collect") &
  ggplot2::theme(legend.position = "bottom")

ggplot2::ggsave("Mapa1_EBIA_Urbano_Rural_2023_2024.png", mapa1_2x2, width = 10, height = 9.2, dpi = 300, bg = "white")

# 4B. Exportar também separados (um arquivo para 2023 e outro para 2024)
mapa1_2023 <- (p_urb_23 + p_rur_23) +
  patchwork::plot_layout(guides = "collect") &
  ggplot2::theme(legend.position = "bottom")

mapa1_2024 <- (p_urb_24 + p_rur_24) +
  patchwork::plot_layout(guides = "collect") &
  ggplot2::theme(legend.position = "bottom")

ggplot2::ggsave("Mapa1_EBIA_Urbano_Rural_2023.png", mapa1_2023, width = 10, height = 5.2, dpi = 300, bg = "white")
ggplot2::ggsave("Mapa1_EBIA_Urbano_Rural_2024.png", mapa1_2024, width = 10, height = 5.2, dpi = 300, bg = "white")

cat("Mapas de 2023 e 2024 exportados com sucesso!\n")

# --- MAPA 2: Painel Triplo dos Três Choques Climáticos (R20mm, CDD e FD) ---
p_r20 <- ggplot(mapa_dados) +
  geom_sf(aes(fill = R20mm_med), color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(option = "mako", direction = -1, name = "Dias/ano") +
  labs(title = "(A) Chuvas Extremas (R20mm)") +
  tema_mapa

p_cdd <- ggplot(mapa_dados) +
  geom_sf(aes(fill = CDD_med), color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(option = "rocket", direction = -1, name = "Dias") +
  labs(title = "(B) Estiagem (CDD)") +
  tema_mapa

p_fd <- ggplot(mapa_dados) +
  geom_sf(aes(fill = FD_med), color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(option = "cividis", direction = -1, name = "Dias/ano") +
  labs(title = "(C) Geadas (FD)") +
  tema_mapa

mapa2_final <- p_r20 + p_cdd + p_fd + plot_layout(ncol = 3)
ggsave("Mapa2_Indicadores_Climaticos.png", mapa2_final, width = 13, height = 4.8, dpi = 300, bg = "white")

# --- MAPA 3: Variação Interanual (2024 menos 2023) de R20mm e IA Rural ---
delta_ia_rur <- svyby(~ebia_total, ~uf + ano, design = plano_desc_rur, svymean, na.rm = TRUE) |>
  as_tibble() |>
  select(uf, ano, ebia_total) |>
  pivot_wider(names_from = ano, values_from = ebia_total, names_prefix = "ia_") |>
  mutate(delta_ia = ia_2024 - ia_2023)

delta_r20 <- clima_uf |>
  filter(ano %in% c(2023, 2024)) |>
  mutate(uf = as.character(uf)) |>
  select(uf, ano, R20mm) |>
  pivot_wider(names_from = ano, values_from = R20mm, names_prefix = "r20_") |>
  mutate(delta_r20 = r20_2024 - r20_2023)

mapa_delta <- estados_sf |>
  left_join(delta_ia_rur, by = "uf") |>
  left_join(delta_r20, by = "uf")

p_d_r20 <- ggplot(mapa_delta) +
  geom_sf(aes(fill = delta_r20), color = "white", linewidth = 0.25) +
  scale_fill_gradient2(low = "#d95f02", mid = "#f7f7f7", high = "#1b7837", midpoint = 0, name = "Δ Dias (2024 - 2023)") +
  labs(title = "(A) Variação nas Chuvas Extremas (Δ R20mm)") +
  tema_mapa

p_d_ia <- ggplot(mapa_delta) +
  geom_sf(aes(fill = delta_ia), color = "white", linewidth = 0.25) +
  scale_fill_gradient2(low = "#2166ac", mid = "#f7f7f7", high = "#b2182b", midpoint = 0, name = "Δ IA Rural (p.p.)") +
  labs(title = "(B) Variação na IA Total Rural (2024 - 2023)") +
  tema_mapa

mapa3_final <- p_d_r20 + p_d_ia
ggsave("Mapa3_Variacao_2023_2024.png", mapa3_final, width = 10, height = 5.2, dpi = 300, bg = "white")

cat("Tabelas e Mapas gerados com sucesso na pasta:\n", getwd(), "\n")




# Tabelas

library(tidyverse)
library(survey)

# ==============================================================================
# PREPARAÇÃO DOS INDICADORES BINÁRIOS DA EBIA (%)
# ==============================================================================
plano_tab <- update(
  plano_br,
  sa_pct       = as.numeric(EBIA == "1") * 100,
  ia_leve_pct  = as.numeric(EBIA == "2") * 100,
  ia_mod_pct   = as.numeric(EBIA == "3") * 100,
  ia_grave_pct = as.numeric(EBIA == "4") * 100,
  insan_total  = as.numeric(EBIA %in% c("2", "3", "4")) * 100,
  insan_mg     = as.numeric(EBIA %in% c("3", "4")) * 100,
  situacao     = ifelse(urbano == 1, "Urbano", "Rural")
)

# ==============================================================================
# TABELA A: INSAN POR REGIÃO EM CADA ANO (2023 E 2024, EM %)
# ==============================================================================
tab_insan_regiao <- svyby(
  ~sa_pct + ia_leve_pct + ia_mod_pct + ia_grave_pct + insan_total + insan_mg,
  by     = ~regiao + ano_factor,
  design = plano_tab,
  FUN    = svymean,
  na.rm  = TRUE
) |>
  as_tibble() |>
  transmute(
    Região              = regiao,
    Ano                 = ano_factor,
    `Segurança (%)`     = round(sa_pct, 2),
    `IA Leve (%)`       = round(ia_leve_pct, 2),
    `IA Moderada (%)`   = round(ia_mod_pct, 2),
    `IA Grave (%)`      = round(ia_grave_pct, 2),
    `InSAN Total (%)`   = round(insan_total, 2),
    `InSAN Mod/Gra (%)` = round(insan_mg, 2)
  ) |>
  arrange(Região, Ano)

print(tab_insan_regiao)

# ==============================================================================
# TABELA B: INSAN URBANO E RURAL PARA CADA ANO (2023 E 2024, EM %)
# ==============================================================================
tab_insan_urb_rur <- svyby(
  ~sa_pct + ia_leve_pct + ia_mod_pct + ia_grave_pct + insan_total + insan_mg,
  by     = ~situacao + ano_factor,
  design = plano_tab,
  FUN    = svymean,
  na.rm  = TRUE
) |>
  as_tibble() |>
  transmute(
    Situação            = situacao,
    Ano                 = ano_factor,
    `Segurança (%)`     = round(sa_pct, 2),
    `IA Leve (%)`       = round(ia_leve_pct, 2),
    `IA Moderada (%)`   = round(ia_mod_pct, 2),
    `IA Grave (%)`      = round(ia_grave_pct, 2),
    `InSAN Total (%)`   = round(insan_total, 2),
    `InSAN Mod/Gra (%)` = round(insan_mg, 2)
  ) |>
  arrange(desc(Situação), Ano)

print(tab_insan_urb_rur)

# ==============================================================================
# TABELA C: CHUVA E EXTREMOS NOS ESTADOS DO SUL (PR, SC, RS — 2023 E 2024)
# ==============================================================================
# Mapeamento dos códigos IBGE do Sul: 41 = PR, 42 = SC, 43 = RS
tab_chuva_sul <- clima_uf |>
  mutate(uf = as.character(uf)) |>
  filter(uf %in% c("41", "42", "43"), ano %in% c(2023, 2024)) |>
  mutate(
    Estado = recode(uf, "41" = "Paraná (PR)", "42" = "Santa Catarina (SC)", "43" = "Rio Grande do Sul (RS)")
  ) |>
  transmute(
    Estado,
    Ano               = ano,
    `Precip. LP (mm)` = round(Prec_LP, 1),
    `R20mm (dias)`    = round(R20mm, 1),
    `Rn1mm (dias)`    = round(Rn1mm, 1),
    `WRain (mm)`      = round(WRain, 1),
    `FD Geada (dias)` = round(FD, 2)
  ) |>
  arrange(Estado, Ano)

print(tab_chuva_sul)

# Exportar as 3 tabelas simples em CSV (abrem direto no Excel)
write.csv2(tab_insan_regiao,  "Tabela_Simples_InSAN_Regiao_Ano.csv", row.names = FALSE)
write.csv2(tab_insan_urb_rur, "Tabela_Simples_InSAN_Urbano_Rural_Ano.csv", row.names = FALSE)
write.csv2(tab_chuva_sul,     "Tabela_Simples_Chuva_Sul_2023_2024.csv", row.names = FALSE)
