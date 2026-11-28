# ==============================================================================
# 041O_Extrair_Taxas_Liquida_Bruta_1992_2025.R
#
# OPEN DATA ANALYSIS: copia do extrator da dissertacao, so com os caminhos
# trocados para data-raw/ e shared-pipeline/. Grava em
# data-raw/harmonizing-br-data/output/ a tabela que este post redistribui em
# data/041O_taxas_liquida_bruta_1992_2025.csv.
#
# Taxas liquida e bruta de matricula na GRADUACAO, Brasil, 1992-2025, com EP.
# Substitui o 041N_Extrair (rascunho de 2026-10-09), que usava o parquet da
# tese: renda positiva, ens_sup_a com pos-graduacao, sem IC.
#
# INDICADORES (por ano e fonte; pesos amostrais):
#   liquida_grad      100 * pessoas 18-24 que frequentam graduacao
#                           / pessoas 18-24 com frequencia escolar conhecida
#   bruta_grad        100 * pessoas de QUALQUER idade que frequentam graduacao
#                           / pessoas 18-24
#   liquida_grad_pos  como liquida_grad, mas graduacao + pos (= ens_sup_a);
#                     ponte com o 041N/041I, nao vai para a figura
#
# CODIGOS DE GRADUACAO (curso que frequenta):
#   PNAD Anual (V0603 ate 2006; V6003 2007+): 5 em todos os regimes
#              (ver R/utils/codigos_curso_pnad.R; pos = 9 / 10 / 11).
#   PNADC: V3003 2012-2014 = 7; V3003A 2015+ = 8; em 2015 convivem os dois
#          questionarios (V3003_curso_old = V3003 antigo).
#
# UNIVERSOS E GEOGRAFIA:
#   - Bases ANTERIORES ao 035 (sem filtro de renda positiva):
#       output/PNAD_Anual_1992_1999.parquet        (mantem renda ausente)
#       output/PNAD_Anual_2001_2015_universo_completo.parquet (import 024:
#           mantem renda zero e quem nao declarou renda, ~3% das pessoas)
#     Universo "todos" = populacao inteira; "renda_declarada" = sensibilidade
#     sem quem nao declarou renda, em todas as fontes.
#       ../5-data/pnadc_consolidado_2012_2025_interview1.rds (1a visita)
#   - PNAD Anual: sem Norte rural (RO, AC, AM, RR, PA, AP) em todos os anos
#     (D03; o IBGE so passou a amostra-lo em 2004 e o import o exclui).
#     PNADC: calculada nas duas geografias; "harmonizada" = mesma exclusao.
#
# ERRO-PADRAO:
#   PNADC: linearizacao com desenho (ids = UPA, strata = Estrato), estimador
#          de razao sobre a amostra inteira (dominio correto).
#   PNAD Anual: a base nao traz UPA/estrato. EP de razao ponderada "como AAS"
#          multiplicado por sqrt(DEFF), com DEFF ESTIMADO por indicador na
#          propria PNADC 2012-2015 (var desenho / var AAS ponderada, geografia
#          harmonizada). O 041I usa DEFF = 2,0 fixo para a liquida; aqui o
#          valor e reportado para comparacao.
#
# SAIDAS (output/):
#   041O_taxas_liquida_bruta_1992_2025.csv  - uma linha por ano x fonte x
#       geografia x universo x indicador
#   041O_deff_pnadc_2012_2015.csv           - DEFF empirico por ano/indicador
#   041O_censup_total_matriculas.csv        - total de matriculas do Censo
#       (educabr2 v6, mesma prioridade de fontes do 222) para conferir o
#       numerador da taxa bruta
#
# Executar da raiz do repositorio. Nao interpola anos sem pesquisa
# (1994, 2000, 2010; 2020-2021 sem 1a visita da PNADC).
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(survey)
  library(readxl)
})
options(scipen = 999, survey.lonely.psu = "adjust")

DIR_OUT   <- here::here("data-raw", "harmonizing-br-data", "output")
PNAD_90   <- file.path(DIR_OUT, "PNAD_Anual_1992_1999.parquet")
# 024 (2026-10-10): copia do 021 que retem quem nao declarou renda (renda NA)
PNAD_00   <- file.path(DIR_OUT, "PNAD_Anual_2001_2015_universo_completo.parquet")
PNADC_RDS <- here::here("data-raw", "pnadc_consolidado_2012_2025_interview1.rds")
CAMINHO_V6 <- here::here("data-raw", "educabr2", "data_tertiary_v6_clean.xlsx")
UF_NORTE <- 11:16
Z95 <- qnorm(0.975)
stopifnot(file.exists(PNAD_90), file.exists(PNAD_00), file.exists(PNADC_RDS))

source(here::here("shared-pipeline", "utils", "codigos_curso_pnad.R"))

# ── Estimador de razao R = sum(w*y) / sum(w*x), EP "AAS ponderado" ───────────
# Linearizacao: z_i = w_i (y_i - R x_i); Var(R) = n/(n-1) sum(z^2) / (sum w x)^2.
# Com x = indicador de dominio, R e a proporcao no dominio.
razao_aas <- function(y, x, w) {
  den <- sum(w * x)
  r <- sum(w * y) / den
  z <- w * (y - r * x)
  n <- length(w)
  c(est = r, se = sqrt(n / (n - 1) * sum(z^2)) / den)
}

linha <- function(ano, fonte, geografia, universo, indicador, est, se,
                  metodo, deff, n_dom, pop, num, ign) {
  data.frame(ano, fonte, geografia, universo, indicador,
             taxa_pct = 100 * est, ep_pct = 100 * se,
             ic_inf = 100 * (est - Z95 * se), ic_sup = 100 * (est + Z95 * se),
             metodo_ep = metodo, deff = deff, n_obs_18_24 = n_dom,
             pop_18_24 = pop, numerador = num, freq_ignorada_pct = ign)
}

# ==============================================================================
# 1. PNADC 2012-2025: desenho exato + DEFF empirico
# ==============================================================================
cat("Carregando cache PNADC...\n")
pc <- readRDS(PNADC_RDS)
pc <- pc[!is.na(pc$peso) & pc$peso > 0 & !is.na(pc$idade), ]
pc$cur <- suppressWarnings(as.integer(pc$V3003_curso))
pc$cur_old <- suppressWarnings(as.integer(pc$V3003_curso_old))
pc$grad <- as.integer(
  (pc$ano <= 2014 & pc$cur %in% 7L) |
  (pc$ano >= 2015 & pc$cur %in% 8L) |
  (pc$ano == 2015 & pc$cur_old %in% 7L))
pc$grad_pos <- as.integer(pc$ens_sup_a)
stopifnot(all(pc$grad <= pc$grad_pos))
pc$d1824 <- as.integer(pc$idade >= 18 & pc$idade <= 24)
pc$harm  <- !(as.integer(pc$uf) %in% UF_NORTE & as.integer(pc$local) == 2L)

# Sanidade dos codigos: idade media de quem frequenta graduacao
idade_grad <- tapply(pc$idade[pc$grad == 1], pc$ano[pc$grad == 1], mean)
print(round(idade_grad, 1))
stopifnot(all(idade_grad > 22 & idade_grad < 30))

est_pnadc <- function(d, geografia, universo) {
  if (geografia == "harmonizada") d <- d[d$harm, ]
  ano <- d$ano[1]
  d$y_liq <- d$grad * d$d1824
  d$y_lp  <- d$grad_pos * d$d1824
  des <- svydesign(ids = ~UPA, strata = ~Estrato, weights = ~peso,
                   data = d[, c("UPA", "Estrato", "peso", "d1824", "grad",
                                "y_liq", "y_lp")], nest = TRUE)
  out <- list()
  specs <- list(
    liquida_grad     = list(y = ~y_liq, yv = d$y_liq),
    liquida_grad_pos = list(y = ~y_lp,  yv = d$y_lp),
    bruta_grad       = list(y = ~grad,  yv = d$grad))
  for (nm in names(specs)) {
    r <- svyratio(specs[[nm]]$y, ~d1824, des)
    est <- as.numeric(coef(r)); se <- as.numeric(SE(r))
    aas <- razao_aas(specs[[nm]]$yv, d$d1824, d$peso)
    out[[nm]] <- linha(ano, "PNAD Continua", geografia, universo, nm, est, se,
      "desenho (UPA/estrato)", (se / aas[["se"]])^2, sum(d$d1824),
      sum(d$peso * d$d1824), sum(d$peso * specs[[nm]]$yv), 0)
  }
  do.call(rbind, out)
}

res_pc <- list()
for (a in sort(unique(pc$ano))) {
  cat("  PNADC", a, "\n")
  d <- pc[pc$ano == a, ]
  res_pc[[length(res_pc) + 1]] <- est_pnadc(d, "harmonizada", "todos")
  res_pc[[length(res_pc) + 1]] <- est_pnadc(d, "nacional", "todos")
  dr <- d[!is.na(d$renda_dom_pcta), ]
  res_pc[[length(res_pc) + 1]] <- est_pnadc(dr, "harmonizada", "renda_declarada")
}
res_pc <- do.call(rbind, res_pc)
rm(pc); invisible(gc())

deff_tab <- res_pc |>
  filter(ano <= 2015, geografia == "harmonizada", universo == "todos") |>
  select(ano, indicador, deff)
deff_ind <- tapply(deff_tab$deff, deff_tab$indicador, mean)
cat("DEFF empirico (PNADC 2012-2015, media):\n"); print(round(deff_ind, 2))
stopifnot(all(deff_ind > 1, deff_ind < 5))

# ==============================================================================
# 2. PNAD Anual 1992-2015 (sem 1994, 2000, 2010)
# ==============================================================================
ler_pnad <- function(f) {
  cols <- c("ano", "idade", "peso", "renda_dom_pcta", "V0602", "V0603")
  if (grepl("2001", f)) cols <- c(cols, "V6003")
  as.data.frame(read_parquet(f, col_select = all_of(cols)))
}
pa <- bind_rows(ler_pnad(PNAD_90), ler_pnad(PNAD_00))
pa <- pa[!is.na(pa$peso) & pa$peso > 0 & !is.na(pa$idade), ]
v0602 <- suppressWarnings(as.integer(pa$V0602))
pa$freq_conhecida <- v0602 %in% c(2L, 4L)
cur <- dplyr::coalesce(suppressWarnings(as.integer(pa$V6003)),
                       suppressWarnings(as.integer(pa$V0603)))
pa$grad <- as.integer(v0602 %in% 2L & cur %in% 5L)
pa$grad_pos <- as.integer(v0602 %in% 2L & cur_superior(pa$ano, cur))
pa$d1824 <- as.integer(pa$idade >= 18 & pa$idade <= 24)
idade_grad_pa <- tapply(pa$idade[pa$grad == 1], pa$ano[pa$grad == 1], mean)
print(round(idade_grad_pa, 1))
stopifnot(all(idade_grad_pa > 22 & idade_grad_pa < 30))

est_pnad <- function(d, universo) {
  ano <- d$ano[1]
  dom <- d$d1824 * d$freq_conhecida          # liquida: freq. conhecida
  ign <- 100 * sum(d$peso * d$d1824 * !d$freq_conhecida) / sum(d$peso * d$d1824)
  specs <- list(
    liquida_grad     = list(y = d$grad * dom,     x = dom),
    liquida_grad_pos = list(y = d$grad_pos * dom, x = dom),
    bruta_grad       = list(y = d$grad,           x = d$d1824))
  out <- lapply(names(specs), function(nm) {
    r <- razao_aas(specs[[nm]]$y, specs[[nm]]$x, d$peso)
    de <- deff_ind[[nm]]
    linha(ano, "PNAD Anual", "harmonizada", universo, nm, r[["est"]],
      r[["se"]] * sqrt(de), "AAS ponderada x sqrt(DEFF PNADC)", de,
      sum(d$d1824), sum(d$peso * d$d1824), sum(d$peso * specs[[nm]]$y), ign)
  })
  do.call(rbind, out)
}

res_pa <- list()
for (a in sort(unique(pa$ano))) {
  d <- pa[pa$ano == a, ]
  # As duas bases (050 e 024) mantem quem nao declarou renda (renda NA):
  # universo completo e sensibilidade sem eles, em todos os anos.
  stopifnot(anyNA(d$renda_dom_pcta))
  res_pa[[length(res_pa) + 1]] <- est_pnad(d, "todos")
  res_pa[[length(res_pa) + 1]] <-
    est_pnad(d[!is.na(d$renda_dom_pcta), ], "renda_declarada")
}
res_pa <- do.call(rbind, res_pa)

# ==============================================================================
# 3. Juntar, checar e gravar
# ==============================================================================
tab <- rbind(res_pa, res_pc)
tab <- tab[order(tab$indicador, tab$geografia, tab$universo, tab$fonte, tab$ano), ]
stopifnot(
  all(is.finite(tab$taxa_pct)), all(tab$taxa_pct > 0),
  all(tab$taxa_pct[tab$indicador != "bruta_grad"] < 100),
  all(tab$ep_pct > 0),
  !anyDuplicated(tab[, c("ano", "fonte", "geografia", "universo", "indicador")]),
  all(tab$taxa_pct[tab$indicador == "liquida_grad"] <=
      tab$taxa_pct[tab$indicador == "liquida_grad_pos"]))

write.csv(tab, file.path(DIR_OUT, "041O_taxas_liquida_bruta_1992_2025.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(deff_tab, file.path(DIR_OUT, "041O_deff_pnadc_2012_2015.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# Censo da Educacao Superior: total de matriculas de graduacao (conferencia)
if (file.exists(CAMINHO_V6)) {
  prioridade <- function(src) dplyr::case_when(
    startsWith(src, "CENSUP") ~ 1, startsWith(src, "Sinopse_CENSUP") ~ 2,
    startsWith(src, "educacao") ~ 3, TRUE ~ 4)
  censo <- read_excel(CAMINHO_V6) |>
    filter(enrollment_type %in% c("Total", "Total_Presencial"),
           year_key >= 1992) |>
    mutate(p = prioridade(data_source),
           tipo = factor(enrollment_type, c("Total", "Total_Presencial"))) |>
    arrange(year_key, tipo, p) |>
    distinct(year_key, .keep_all = TRUE) |>
    transmute(ano = year_key, censup_matriculas = numbahs,
              serie = as.character(enrollment_type), fonte = data_source)
  write.csv(censo, file.path(DIR_OUT, "041O_censup_total_matriculas.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
}

# Resumo no console
resumo <- tab |>
  filter(universo == ifelse(fonte == "PNAD Anual" & ano >= 2001,
                            "renda_declarada", "todos"),
         geografia == "harmonizada") |>
  select(ano, fonte, indicador, taxa_pct, ic_inf, ic_sup) |>
  mutate(across(c(taxa_pct, ic_inf, ic_sup), ~ round(.x, 2)))
print(tidyr::pivot_wider(resumo, names_from = indicador,
                         values_from = c(taxa_pct, ic_inf, ic_sup)) |>
        select(ano, fonte, starts_with("taxa")), n = 60)
cat("OK\n")
