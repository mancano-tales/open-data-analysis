# ==============================================================================
# SCRIPT: shared-pipeline/pnadc/043_Extrair_Rede_Publica_Privada.R
#
# Extracao da base por rede (publica ou privada) usada pelas figuras de
# Wagstaff por rede. Separada em 2026-11-28 do antigo plot.R do post
# wagstaff-rede-publica-privada-timeseries (script 043 da dissertacao), sem
# mudar a logica: o plot.R do post passou a ser o 097I da dissertacao, que le
# a base gravada aqui.
#
# ENTRADAS: data-raw/pnad_anual_raw/ (shared-pipeline/pnadc/020) e
#           data-raw/pnadc_raw/ (shared-pipeline/pnadc/000)
# SAIDA:    data-raw/rede-publica-privada/dados_rede_publica_privada_2001_2025.rds
#
# Cabecalho original do 043 a seguir.
# ==============================================================================
# OBJETIVO: Série temporal (2001-2024) do índice de Wagstaff de concentração
#           de renda no acesso ao ensino superior -- geral, rede pública e
#           rede privada -- a pedido do autor após ver os índices de
#           Erreygers agregados por período em 042. Mesma base de dados de
#           042_Curva_Concentracao_Rede_Antes_Depois_Cotas.R (PNAD Anual
#           2001-2015 via V6002 + PNAD Contínua 2016-2024 via V3002A), mas
#           ano a ano em vez de agrupado em 3 períodos, e Wagstaff em vez de
#           Erreygers.
#
# ÍNDICE DE WAGSTAFF: W = CI / (1 - μ) -- normaliza o Concentration Index
#   (Kakwani) pela prevalência, permitindo comparar anos/grupos com taxas de
#   acesso (μ) muito diferentes (ex: rede pública tem prevalência muito
#   menor que rede privada na população 18-24). Mesma fórmula de
#   020_PNADC_Indices_Concentracao.R (calc_ci_indices()). Reaproveitada
#   aqui ao lado de Erreygers (E = 4μ×CI) para comparação -- ver nota no
#   .qmd sobre a diferença de leitura entre as duas métricas.
#
# COBERTURA DOS QUESTIONÁRIOS (pergunta do autor, verificada nesta sessão):
#   PNAD/PNADC NÃO foram a campo em 2010 (ano censitário -- Censo
#   Demográfico substitui a PNAD nesse ano, prática histórica do IBGE).
#   PNADC 2020-2021: a pesquisa trimestral rodou normalmente durante a
#   pandemia, mas o arquivo padrão de "1ª entrevista" (visita anual com
#   VD5008/renda domiciliar per capita, que é o que toda a pipeline deste
#   projeto usa) NÃO está disponível via PNADcIBGE::get_pnadc() para esses
#   dois anos -- testado diretamente nesta sessão:
#     get_pnadc(year=2020, interview=1, ...) -> "Data unavailable for
#     selected interview and year." (idem 2021)
#   Isso é consistente com a decisão D11 já documentada no projeto
#   (harmonization_decisions.md): o IBGE adotou entrevista por telefone
#   (CATI) na pandemia e publicou arquivos especiais/retroponderados
#   distintos do desenho padrão, que o projeto optou por não usar por
#   problemas de comparabilidade de modo de coleta -- não porque a
#   pergunta de rede de ensino tenha sido removida do questionário.
#   Portanto: TODOS os anos em que a pesquisa-padrão deste projeto está
#   disponível (2001-2009, 2011-2019, 2022-2024 -- 21 anos) têm a pergunta
#   de rede de ensino com cobertura plena para quem está matriculado no
#   superior (testado e confirmado em 041/042); os únicos anos realmente
#   ausentes da série são 2010 (sem PNAD) e 2020-2021 (sem arquivo-padrão
#   de 1ª entrevista neste pipeline).
#
# EXTRAÇÃO: idêntica a 042_Curva_Concentracao_Rede_Antes_Depois_Cotas.R
#   (funções extrair_pnad_anual()/extrair_pnadc() copiadas de lá, incluindo
#   a correção de códigos V6003 documentada naquele script e agora também
#   corrigida em 020_PNAD_Anual_Manual_Import_2001_2015.R).
# ==============================================================================
#
#suppressPackageStartupMessages({
#  library(PNADcIBGE)
#  library(dplyr)
#  library(readr)
#  library(stringr)
#  library(ggplot2)
#  library(here)
#  library(patchwork)
#})
# Codigos de curso da PNAD Anual por regime de dicionario (D22): cur_superior().
source(here::here("shared-pipeline", "utils", "codigos_curso_pnad.R"))

PNAD_RAW_DIR <- here::here("data-raw", "pnad_anual_raw")   # escrito por shared-pipeline/pnadc/020
PNADC_RAW_DIR <- here::here("data-raw", "pnadc_raw")       # escrito por shared-pipeline/pnadc/000

ANOS_PNAD_ANUAL <- c(
  2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2011,
  2012, 2013, 2014, 2015
)
ANOS_PNADC <- c(2016, 2017, 2018, 2019, 2022, 2023, 2024, 2025)

# ==============================================================================
# 1. EXTRAÇÃO -- idêntica a 042 (ver aquele script para o achado crítico
#    sobre V6002/V3002A e a correção de códigos)
# ==============================================================================
parse_sas_dict <- function(sas_file, vars_of_interest) {
  linhas <- readLines(sas_file, encoding = "latin1", warn = FALSE)
  linhas <- iconv(linhas, from = "latin1", to = "ASCII", sub = "")
  linhas <- stringr::str_squish(linhas)
  posicoes <- data.frame(var = character(), start = integer(), width = integer(), stringsAsFactors = FALSE)
  for (v in vars_of_interest) {
    idx <- grep(paste0("^@\\s*[0-9]+\\s+", v, "(\\s+|$)"), linhas, ignore.case = TRUE)
    if (length(idx) > 0) {
      linha_var <- linhas[idx[1]]
      start_str <- stringr::str_extract(linha_var, "(?<=@)[0-9]+")
      parte_final <- strsplit(linha_var, v, fixed = TRUE)[[1]]
      if (length(parte_final) >= 2) {
        width_str <- stringr::str_extract(parte_final[2], "[0-9]+")
        start_pos <- as.integer(start_str)
        width <- as.integer(width_str)
        if (!is.na(start_pos) && !is.na(width)) {
          posicoes <- bind_rows(posicoes, data.frame(var = v, start = start_pos, width = width))
        }
      }
    }
  }
  posicoes %>%
    mutate(end = start + width - 1) %>%
    arrange(start)
}

achar_arquivo <- function(dir, padrao) {
  fs <- list.files(dir, recursive = TRUE, full.names = TRUE, pattern = padrao, ignore.case = TRUE)
  fs <- fs[!grepl("temp_|/temp", fs)]
  if (length(fs) == 0) {
    return(NA_character_)
  }
  fs[1]
}

extrair_pnad_anual <- function(ano) {
  cat(sprintf("Lendo PNAD Anual %d (cache local em data-raw/pnad_anual_raw/)...\n", ano))
  dir_ano <- file.path(PNAD_RAW_DIR, as.character(ano))
  sas_path <- achar_arquivo(dir_ano, "input.*PES.*\\.(txt|sas)$")
  txt_path <- achar_arquivo(dir_ano, "^PES[0-9]+\\.(txt|dat)$")
  if (is.na(sas_path) || is.na(txt_path)) stop(sprintf("Arquivos PNAD Anual %d nao encontrados", ano))

  vars <- c("V0602", "V6002", "V6003", "V0603", "V8005", "V4722", "V4724", "V4729")
  dict <- parse_sas_dict(sas_path, vars)
  col_pos <- fwf_positions(start = dict$start, end = dict$end, col_names = dict$var)
  df <- read_fwf(txt_path, col_positions = col_pos, col_types = cols(.default = col_character()), progress = FALSE)

  if (!"V6003" %in% names(df)) df$V6003 <- NA_character_
  if (!"V0603" %in% names(df)) df$V0603 <- NA_character_
  # cur_: curso atual, harmonizado entre regimes -- mesma lógica de coalesce
  # de 035_Splice_Microdados.R (V6003 2007+, V0603 pré-2007). Códigos
  # corrigidos em 020_PNAD_Anual_Manual_Import_2001_2015.R em 2026-06-30
  # (ver aquele script e 042 para o achado completo).
  cur_ <- coalesce(suppressWarnings(as.integer(df$V6003)), suppressWarnings(as.integer(df$V0603)))
  # Codigos de superior por regime (1992-99 / 2001-06 / 2007+) em
  # codigos_curso_pnad.R (D22, 2026-09-15). O `if (ano >= 2007) c(5, 11) else
  # c(5, 9)` anterior contava pre-vestibulandos (cod. 9 em 2001-2006) como
  # universitarios.

  df %>%
    mutate(
      ano_ = as.integer(ano),
      idade_ = suppressWarnings(as.integer(V8005)),
      peso_ = suppressWarnings(as.numeric(V4729)),
      # V4722 usa 999999999999 (doze noves) para "sem declaracao" — mesma
      # sentinela tratada no 050 (D20). Sem isto, 1,5-5,2% dos 18-24 por ano
      # (pico 2011-2013) entravam com renda 1e12 e ocupavam o topo do ranking
      # de renda, rebaixando o indice em ~5% nos anos PNAD (plano 2026-09-15,
      # WP3). O NA cai no filtro renda > 0 abaixo.
      renda_ = {
        v <- suppressWarnings(as.numeric(V4722))
        ifelse(!is.na(v) & v >= 999999999999, NA_real_, v) /
          suppressWarnings(as.numeric(V4724))
      },
      ens_sup_a_ = as.integer(
        !is.na(suppressWarnings(as.integer(V0602))) & suppressWarnings(as.integer(V0602)) == 2L &
          cur_superior(ano_, cur_)
      ),
      # V6002: 2 = Rede PÚBLICA, 4 = Rede PRIVADA
      rede_pub_ = as.integer(ens_sup_a_ == 1L & V6002 == "2"),
      rede_priv_ = as.integer(ens_sup_a_ == 1L & V6002 == "4")
    ) %>%
    transmute(
      ano = ano_, idade = idade_, peso = peso_, renda_dom_pcta = renda_,
      ens_sup_a = ens_sup_a_, rede_pub = rede_pub_, rede_priv = rede_priv_
    ) %>%
    filter(
      idade >= 18, idade <= 24,
      !is.na(renda_dom_pcta), renda_dom_pcta > 0,
      !is.na(peso), peso > 0
    )
}

extrair_pnadc <- function(ano) {
  cat(sprintf("Lendo PNADC %d (cache local em data-raw/pnadc_raw/)...\n", ano))
  d <- get_pnadc(
    year = ano, interview = 1,
    vars = c("V2009", "V3002", "V3003A", "V3002A", "VD5008"),
    labels = FALSE, deflator = FALSE, design = FALSE,
    reload = FALSE, savedir = PNADC_RAW_DIR
  )
  peso_col <- intersect(c("V1032", "V1027", "V1028"), names(d))[1]
  stopifnot(!is.na(peso_col))

  d %>%
    transmute(
      ano = ano,
      idade = as.numeric(V2009),
      peso = as.numeric(.data[[peso_col]]),
      renda_dom_pcta = as.numeric(VD5008),
      ens_sup_a = as.integer(
        !is.na(V3002) & as.numeric(V3002) == 1 &
          !is.na(V3003A) & as.numeric(V3003A) %in% 8:11
      ),
      # V3002A: 1 = Rede PRIVADA, 2 = Rede PÚBLICA (INVERTIDO vs V6002)
      rede_pub = as.integer(ens_sup_a == 1L & as.numeric(V3002A) == 2),
      rede_priv = as.integer(ens_sup_a == 1L & as.numeric(V3002A) == 1)
    ) %>%
    filter(
      idade >= 18, idade <= 24,
      !is.na(renda_dom_pcta), renda_dom_pcta > 0,
      !is.na(peso), peso > 0
    )
}

OUTPUT_DIR_RES <- here::here("data-raw", "rede-publica-privada")   # caches/resultados deste script
dir.create(OUTPUT_DIR_RES, showWarnings = FALSE, recursive = TRUE)
CACHE_RDS <- file.path(OUTPUT_DIR_RES, "dados_rede_publica_privada_2001_2025.rds")
if (file.exists(CACHE_RDS)) {
  cat(sprintf("[cache] Reaproveitando extração já salva em %s\n", CACHE_RDS))
  dados <- readRDS(CACHE_RDS)
} else {
  dados <- bind_rows(
    bind_rows(lapply(ANOS_PNAD_ANUAL, extrair_pnad_anual)),
    bind_rows(lapply(ANOS_PNADC, extrair_pnadc))
  ) %>% arrange(ano)
  # Salva para reuso futuro (evita repetir ~10 min de extração bruta a cada
  # nova pergunta sobre estes mesmos dados)
  saveRDS(dados, CACHE_RDS)
}
cat(sprintf("\n[dados] %s linhas (18-24 anos, todas as fontes)\n", format(nrow(dados), big.mark = ".")))
