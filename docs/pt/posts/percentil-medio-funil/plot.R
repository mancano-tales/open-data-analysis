# ==============================================================================
# SCRIPT: 097H_Tese_Wagstaff_Decomposicao_Funil.R
#
# Figura de tese (2026-09-21). Substitui a 097G no corpo do capitulo 0202
# (secao "Elegibilidade e ensino medio"); a 097G passa a figura de apendice
# (serie condicional re-ranqueada, para o dialogo com Salata et al. 2025).
# Duas figuras promovidas: (1) decomposicao exata de W(superior) em
# elegibilidade + transicao, tres linhas no estilo da 097G; (2) posicao media
# de renda (percentil) de concluintes do EM e ingressantes -- a mesma
# identidade lida em percentis, figura independente a pedido do autor.
#
# PROBLEMA QUE MOTIVA. A @fig-wagstaff-transicao-condicional (097G) plota a
# serie condicional PADRAO -- W do ingresso entre concluintes do EM com o rank
# de renda RECOMPUTADO dentro dos concluintes -- e o capitulo le a distancia
# entre ela e a serie cheia do superior como "a parte da desigualdade de
# acesso que passa pelo funil". Essa leitura nao tem identidade algebrica por
# tras: populacoes, rankings e normalizacoes (1 - mu) diferem, e a "fracao"
# resultante muda conforme se use W ou C (38% vs 57% em 1992).
#
# DECOMPOSICAO EXATA. Para desfecho binario y, C_y = 2 E[r | y = 1] - 1 (duas
# vezes a posicao media de renda de quem tem o desfecho, menos um). Como
# ens_sup ⊆ medio_completo (D19), a posicao media telescopa ao longo do funil:
#
#   C_sup = [ 2 (E[r|EM] - 1/2) ] + [ 2 (E[r|sup] - E[r|EM]) ]
#         =        C_EM           +   2 cov(t, r | e = 1) / mu_{t|e}
#         =   elegibilidade       +   transicao entre elegiveis
#
# onde r e o rank fracionario de renda NA COORTE INTEIRA, mantido para os
# concluintes (nao recomputado). O segundo termo e a concentracao do ingresso
# entre os concluintes medida com o rank nacional. Recomputar o rank dentro dos
# concluintes (097F/097G) e o que quebra a identidade.
#
# NORMALIZACAO. W_sup = C_sup / (1 - mu_sup). Dividindo AMBOS os termos pelo
# mesmo (1 - mu_sup) a soma continua exata e o topo da pilha e exatamente a
# serie W_sup da 097D/097G. As fracoes C_EM / C_sup sao invariantes a essa
# escala. NAO usar W_EM = C_EM / (1 - mu_EM) como parcela: denominador errado.
#
# RESSALVAS. (i) Atribuicao sequencial: fixar a transicao primeiro da C_EM
# como parcela da elegibilidade; a ordem inversa daria outra particao. A ordem
# aqui e a do funil real. (ii) O termo da transicao nao e um indice limitado
# em [-1, 1]: os concluintes ocupam faixa comprimida do ranking nacional, entao
# a covariancia com r tem teto menor. E uma contribuicao, nao uma medida
# autonoma -- a serie re-ranqueada do 097F continua util como tal.
#
# METODO. Mesmo estimador do 097D/097F (GLM ponderado em y*, Kish DEFF = 2.0),
# mesma amostra (ANO_SPLICE = 2015, renda > 0, 18-24). Para o termo da
# transicao a regressao roda so nos concluintes, com r nacional e y* escalado
# pela variancia ponderada de r NESSE grupo (nao em torno de 0,5), de modo que
# o coeficiente seja exatamente 2 cov(t, r | e = 1) / mu_{t|e}. A identidade
# e verificada numericamente (stop() se nao fechar).
#
# FONTES:   output/Microdados_Todas_Idades_1992_2025.parquet
# SAIDAS:   output/097H_wagstaff_decomposicao_funil.rds (tabela)
#           output/graphs/<timestamp>_097H_*.png/.pdf
#           PROMOVER = TRUE: 6-images-tables/final/wagstaff-decomposicao-funil/
#                            6-images-tables/final/percentil-medio-funil/
# VER TAMBEM: 097F (diagnostico, serie re-ranqueada), 097G (agora apendice)
# ==============================================================================

MOSTRAR_TITULO <- FALSE
MOSTRAR_FONTE  <- FALSE

# IDIOMA (2026-10-21, mesmo esquema do 097D): FIG_IDIOMA=pt (padrao) ou en.
IDIOMA <- Sys.getenv("FIG_IDIOMA", "pt")
stopifnot(IDIOMA %in% c("pt", "en"))
SUFIXO <- if (IDIOMA == "pt") "-pt" else ""
TXT <- list(
  pt = list(
    serie = c("Ingressou na educação terciária", "Elegibilidade (ensino médio)",
              "Transição (entre concluintes)"),
    grupos = c("Concluiu o ensino médio", "Ingressou na educação terciária"),
    coorte = "Coorte inteira (p50)",
    x = "Ano", y_w = "Índice de Wagstaff (W)", y_p = "Percentil médio de renda"
  ),
  en = list(
    serie = c("Entered tertiary", "Eligibility (upper secondary)",
              "Transition (among completers)"),
    grupos = c("Completed upper secondary", "Entered tertiary"),
    coorte = "Whole cohort (p50)",
    x = "Year", y_w = "Wagstaff index (W)", y_p = "Mean income percentile"
  )
)[[IDIOMA]]

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(survey)
  library(here)
  library(patchwork)
})

source(here::here("shared-pipeline", "utils", "plot_theme.R"))
theme_set(thesis_theme(base_size = 14))
options(survey.lonely.psu = "adjust")

BASE_DIR   <- here::here("data-raw", "harmonizing-br-data")
ANO_SPLICE <- 2015L
IDADE_MIN  <- 18L
IDADE_MAX  <- 24L

# ==============================================================================
# 1. ESTIMADOR -- copia do 097F, mais uma variante com rank externo
# ==============================================================================
weighted_frac_rank <- function(x, w) {
  Nw <- sum(w)
  ord <- order(x)
  x_s <- x[ord]
  w_s <- w[ord]
  cumw <- cumsum(w_s)
  r_s <- (cumw - w_s / 2) / Nw
  runs <- rle(x_s)
  pos <- 1L
  for (k in seq_along(runs$lengths)) {
    len <- runs$lengths[k]
    if (len > 1L) {
      idx <- pos:(pos + len - 1L)
      r_s[idx] <- weighted.mean(r_s[idx], w_s[idx])
    }
    pos <- pos + len
  }
  r <- numeric(length(x))
  r[ord] <- r_s
  r
}

# C = 2 cov_w(y, r) / mu via GLM ponderado. Com r dado (nao recomputado), a
# variancia usada em y* e a variancia ponderada de r em torno da SUA media
# ponderada; quando r e o rank da propria amostra essa media e exatamente 0,5
# e o resultado coincide com o calc_C_W do 097F.
calc_C_rank <- function(y, w, r) {
  ok <- !is.na(y) & !is.na(w) & !is.na(r) & w > 0
  y <- y[ok]; w <- w[ok]; r <- r[ok]
  if (length(y) < 20) return(data.frame(mu = NA, C = NA, se_C = NA))
  mu <- weighted.mean(y, w)
  if (mu <= 0 | mu >= 1) return(data.frame(mu = NA, C = NA, se_C = NA))
  r_bar <- weighted.mean(r, w)
  var_r <- weighted.mean((r - r_bar)^2, w)
  y_star <- 2 * var_r * (y / mu)
  des <- svydesign(ids = ~1, weights = ~w, data = data.frame(y_star = y_star, r = r, w = w))
  fit <- svyglm(y_star ~ r, design = des)
  data.frame(mu = mu,
             C = as.numeric(coef(fit)["r"]),
             se_C = as.numeric(SE(fit)["r"]) * sqrt(2.0))
}

# ==============================================================================
# 2. CALCULO -- por ano, 18-24: C_sup, C_EM (coorte) e T (concluintes, r nacional)
# ==============================================================================
FORCE_RECALC <- FALSE
CACHE <- file.path(BASE_DIR, "output", "097H_wagstaff_decomposicao_funil.rds")

if (file.exists(CACHE) && !FORCE_RECALC) {
  cat("Lendo cache:", CACHE, "\n")
  dec <- readRDS(CACHE)
} else {
  cat("Carregando microdados...\n")
  df <- read_parquet(
    file.path(BASE_DIR, "output/Microdados_Todas_Idades_1992_2025.parquet"),
    col_select = c("ano", "fonte", "idade", "peso", "renda_dom_pcta",
                   "renda_real", "medio_completo", "ens_sup")
  )
  base <- df |>
    filter(!is.na(peso), !is.na(renda_real), !is.na(renda_dom_pcta),
           renda_dom_pcta < 99999999999, renda_real > 0,
           !(fonte == "PNAD Contínua" & ano <= ANO_SPLICE),
           !is.na(medio_completo), !is.na(ens_sup),
           idade >= IDADE_MIN, idade <= IDADE_MAX)

  viol <- base |> filter(ens_sup == 1L, medio_completo == 0L) |> nrow()
  if (viol > 0) stop("Hierarquia violada: ", viol, " linhas com ens_sup=1 e medio_completo=0")

  res_list <- list()
  for (ano_cor in sort(unique(base$ano))) {
    d <- base |> filter(ano == ano_cor)
    ok <- d$peso > 0
    d <- d[ok, ]
    # rank nacional (coorte 18-24 inteira), calculado UMA vez e reaproveitado
    d$r <- weighted_frac_rank(d$renda_real, d$peso)
    d_eleg <- d |> filter(medio_completo == 1L)

    r_sup <- calc_C_rank(d$ens_sup,        d$peso,      d$r)
    r_em  <- calc_C_rank(d$medio_completo, d$peso,      d$r)
    r_T   <- calc_C_rank(d_eleg$ens_sup,   d_eleg$peso, d_eleg$r)   # rank NAO recomputado

    # posicoes medias de renda (percentis) -- leitura direta da identidade
    rank_em  <- with(d_eleg, weighted.mean(r, peso))
    rank_sup <- with(d[d$ens_sup == 1L, ], weighted.mean(r, peso))

    res_list[[length(res_list) + 1]] <- data.frame(
      ano = ano_cor,
      mu_sup = r_sup$mu, C_sup = r_sup$C, se_sup = r_sup$se_C,
      mu_em  = r_em$mu,  C_em  = r_em$C,  se_em  = r_em$se_C,
      mu_T   = r_T$mu,   C_T   = r_T$C,   se_T   = r_T$se_C,
      rank_em = rank_em, rank_sup = rank_sup
    )
    cat(sprintf("  %d ok\n", ano_cor))
  }
  dec <- bind_rows(res_list)
  saveRDS(dec, CACHE)
}

# ==============================================================================
# 3. VERIFICACAO DA IDENTIDADE
# ==============================================================================
dec <- dec |>
  mutate(
    soma       = C_em + C_T,
    erro       = soma - C_sup,
    erro_rank  = (2 * (rank_em - 0.5) - C_em),          # C_EM = 2(E[r|EM] - 1/2)
    erro_rank2 = (2 * (rank_sup - rank_em) - C_T),      # T    = 2(E[r|sup] - E[r|EM])
    share_em   = C_em / C_sup,
    W_sup      = C_sup / (1 - mu_sup),
    se_W_sup   = se_sup / (1 - mu_sup),
    W_part_em  = C_em / (1 - mu_sup),   # parcela da elegibilidade, escala de W_sup
    W_part_T   = C_T  / (1 - mu_sup)    # parcela da transicao,     escala de W_sup
  )

cat(sprintf("\nVerificacao  C_sup = C_EM + T      : |erro| max = %.2e\n", max(abs(dec$erro))))
cat(sprintf("Verificacao  C_EM  = 2(E[r|EM]-1/2) : |erro| max = %.2e\n", max(abs(dec$erro_rank))))
cat(sprintf("Verificacao  T     = 2(E[r|sup]-E[r|EM]): |erro| max = %.2e\n", max(abs(dec$erro_rank2))))
if (max(abs(dec$erro)) > 1e-6) stop("Decomposicao nao fecha: |erro| max = ", max(abs(dec$erro)))

# Cruzamento com o cache do 097F: C_sup e C_em devem ser identicos
CACHE_097F <- file.path(BASE_DIR, "output", "097F_diag_wagstaff_transicao_decomposicao.rds")
if (file.exists(CACHE_097F)) {
  f <- readRDS(CACHE_097F) |> filter(faixa == "Ages 18-24")
  chk <- dec |>
    left_join(f |> filter(serie == "Tertiary access (all)") |> select(ano, C_sup_097F = C), by = "ano") |>
    left_join(f |> filter(serie == "Upper secondary completion (all)") |> select(ano, C_em_097F = C), by = "ano") |>
    left_join(f |> filter(serie == "Tertiary access | completed US") |> select(ano, C_cond_rerank = C), by = "ano")
  cat(sprintf("Cruzamento 097F: |C_sup - C_sup_097F| max = %.2e ; |C_em - C_em_097F| max = %.2e\n",
              max(abs(chk$C_sup - chk$C_sup_097F), na.rm = TRUE),
              max(abs(chk$C_em - chk$C_em_097F), na.rm = TRUE)))
  dec <- chk
}

cat("\nTABELA -- anos-marco:\n")
print(dec |>
        filter(ano %in% c(1992L, 1999L, 2004L, 2009L, 2014L, 2019L, max(ano))) |>
        transmute(ano,
                  C_sup = round(C_sup, 3), C_em = round(C_em, 3), T = round(C_T, 3),
                  share_em = round(share_em, 2),
                  p_EM = round(100 * rank_em), p_sup = round(100 * rank_sup),
                  W_sup = round(W_sup, 3),
                  T_rerank_097F = round(C_cond_rerank, 3)) |>
        as.data.frame(), row.names = FALSE)

# ==============================================================================
# 4. BANNER DE GOVERNO -- identico ao 097G
# ==============================================================================
FIM_DADOS <- max(dec$ano)
ANOS_EIXO <- ANOS_TRANSICAO_GOV

GOV <- data.frame(
  nome      = NOMES_GOV_CURTO,
  xband_min = ANOS_EIXO,
  xband_max = c(ANOS_EIXO[-1], FIM_DADOS),
  stringsAsFactors = FALSE
)
GOV$x_label     <- (GOV$xband_min + GOV$xband_max) / 2
idx_ultimo <- nrow(GOV)
GOV$x_label[idx_ultimo] <- GOV$xband_min[idx_ultimo]
GOV$seg_min <- GOV$xband_min + 0.08
GOV$seg_max <- GOV$xband_max - 0.08

# Barras de largura 0,8 em 1992 e 2025 precisam de limits explicitos (ver 097F)
scale_x_compartilhada <- scale_x_anos_tese(
  anos   = c(ANOS_EIXO, FIM_DADOS),
  limits = c(min(dec$ano) - 0.6, FIM_DADOS + 0.6),
  expand = expansion(mult = c(0.015, 0), add = c(0, 1.8))
)

TAMANHO_EIXO_MM <- 8 / .pt

p_banner <- ggplot(GOV) +
  geom_segment(aes(x = seg_min, xend = seg_max, y = 0.12, yend = 0.12),
               colour = "grey75", linewidth = 0.5) +
  geom_text(data = GOV[-idx_ultimo, ], aes(x = x_label, y = 0.55, label = nome),
            hjust = 0.5, size = TAMANHO_EIXO_MM, fontface = "bold",
            colour = "#222222", family = THESIS_FONT) +
  geom_text(data = GOV[idx_ultimo, ], aes(x = x_label, y = 0.55, label = nome),
            hjust = 0, size = TAMANHO_EIXO_MM, fontface = "bold",
            colour = "#222222", family = THESIS_FONT) +
  scale_x_compartilhada +
  scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(x = NULL, y = NULL) +
  theme_void(base_family = THESIS_FONT) +
  theme(plot.margin = margin(2, 5.5, 1, 5.5))

# ==============================================================================
# 5. FIGURA 1 -- tres linhas no estilo da 097G: total (azul) = elegibilidade
#    (laranja) + transicao (verde), todas na escala de W_sup
#    (pedido do autor, 2026-09-21: linhas juntas como na outra figura de
#    Wagstaff, nao pilha).
#    ATENCAO: a laranja aqui e C_EM / (1 - mu_sup) -- a PARCELA -- e nao a
#    W_EM = C_EM / (1 - mu_EM) da 097G (0,50 vs 0,57 em 1992). E o preco de a
#    soma laranja + verde ser exatamente a azul.
# ==============================================================================
NIVEIS_SERIE <- c("W_sup", "W_part_em", "W_part_T")
LBL_SERIE <- setNames(TXT$serie, c("W_sup", "W_part_em", "W_part_T"))
COR_SERIE <- c(W_sup = PALETA_QUALITATIVA[[2]], W_part_em = PALETA_QUALITATIVA[[1]],
               W_part_T = PALETA_QUALITATIVA[[3]])
LTY_SERIE <- c(W_sup = "solid", W_part_em = "solid", W_part_T = "dashed")
SHP_SERIE <- c(W_sup = 17, W_part_em = 16, W_part_T = 15)

data_lines <- bind_rows(
  dec |> transmute(ano, serie = "W_sup",     valor = W_sup,     se = se_W_sup),
  dec |> transmute(ano, serie = "W_part_em", valor = W_part_em, se = se_em / (1 - mu_sup)),
  dec |> transmute(ano, serie = "W_part_T",  valor = W_part_T,  se = se_T  / (1 - mu_sup))
) |>
  mutate(serie = factor(serie, levels = NIVEIS_SERIE),
         lower = valor - 1.96 * se, upper = valor + 1.96 * se) |>
  arrange(serie, ano) |>
  mutate(seg = cumsum(c(1L, as.integer(diff(ano) > 1L))), .by = serie)

p_lines <- ggplot() +
  geom_ribbon(data = data_lines,
              aes(x = ano, ymin = lower, ymax = upper, group = interaction(serie, seg)),
              fill = "grey50", alpha = 0.3) +
  geom_line(data = data_lines,
            aes(x = ano, y = valor, colour = serie, linetype = serie,
                group = interaction(serie, seg)),
            linewidth = 1.0) +
  geom_point(data = data_lines,
             aes(x = ano, y = valor, colour = serie, shape = serie),
             size = 2.4) +
  scale_colour_manual(name = NULL, values = COR_SERIE, labels = LBL_SERIE) +
  scale_linetype_manual(name = NULL, values = LTY_SERIE, labels = LBL_SERIE) +
  scale_shape_manual(name = NULL, values = SHP_SERIE, labels = LBL_SERIE) +
  # Em PT os rotulos nao cabem numa fila (o terceiro saia cortado, 2026-10-21)
  guides(colour = guide_legend(nrow = if (IDIOMA == "pt") 2 else 1, byrow = TRUE)) +
  scale_x_compartilhada +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.05)),
                     labels = function(x) formatC(x, format = "f", digits = 1,
                                                  decimal.mark = if (IDIOMA == "pt") "," else ".")) +
  labs(x = TXT$x, y = TXT$y_w) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position  = "bottom",
    legend.box       = "horizontal",
    legend.text      = element_text(size = 9),
    legend.key.size  = unit(0.7, "lines"),
    legend.spacing.x = unit(0.15, "cm"),
    plot.margin      = margin(6, 5.5, 2, 5.5)
  )

p_fig1 <- p_banner / p_lines + plot_layout(heights = c(1, 11))
salvar_grafico(p_fig1, prefixo = paste0("097H_Tese_Wagstaff_Decomposicao_Funil_", IDIOMA),
               largura = LARGURA_TEXTO, altura = ALTURA_ALTA, unidades = "in", formato = "png")
salvar_grafico(p_fig1, prefixo = paste0("097H_Tese_Wagstaff_Decomposicao_Funil_", IDIOMA),
               largura = LARGURA_TEXTO, altura = ALTURA_ALTA, unidades = "in", formato = "pdf")

# ==============================================================================
# 6. FIGURA 2 (independente) -- posicao media de renda ao longo do funil: a
#    mesma identidade lida em percentis. Coorte = p50 por construcao;
#    C_EM = 2 (p_EM - 50)/100 ; T = 2 (p_sup - p_EM)/100.
# ==============================================================================
d_rank <- dec |>
  transmute(ano, g_em = 100 * rank_em, g_sup = 100 * rank_sup) |>
  pivot_longer(-ano, names_to = "grupo", values_to = "percentil") |>
  mutate(grupo = factor(grupo, levels = c("g_em", "g_sup"), labels = TXT$grupos)) |>
  arrange(grupo, ano) |>
  mutate(seg = cumsum(c(1L, as.integer(diff(ano) > 1L))), .by = grupo)

COR_RANK <- setNames(c(PALETA_QUALITATIVA[[1]], PALETA_QUALITATIVA[[2]]), TXT$grupos)
SHP_RANK <- setNames(c(16, 17), TXT$grupos)

p_rank <- ggplot(d_rank, aes(x = ano, y = percentil, colour = grupo, group = interaction(grupo, seg))) +
  geom_hline(yintercept = 50, colour = "grey55", linewidth = 0.4, linetype = "dotted") +
  geom_line(linewidth = 1.0) +
  geom_point(aes(shape = grupo), size = 2.4) +
  annotate("text", x = min(dec$ano) - 0.4, y = 50, label = TXT$coorte,
           hjust = 0, vjust = -0.5, size = 8 / .pt, colour = "grey40", family = THESIS_FONT) +
  scale_colour_manual(name = NULL, values = COR_RANK) +
  scale_shape_manual(name = NULL, values = SHP_RANK) +
  scale_x_compartilhada +
  scale_y_continuous(limits = c(45, 90), breaks = seq(50, 90, 10)) +
  labs(x = TXT$x, y = TXT$y_p) +
  guides(colour = guide_legend(nrow = 1)) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position  = "bottom",
    legend.text      = element_text(size = 9),
    legend.key.size  = unit(0.7, "lines"),
    plot.margin      = margin(6, 5.5, 2, 5.5)
  )

p_fig2 <- p_banner / p_rank + plot_layout(heights = c(1, 11))
salvar_grafico(p_fig2, prefixo = paste0("097H_Tese_Percentil_Medio_Funil_", IDIOMA),
               largura = LARGURA_TEXTO, altura = ALTURA_PADRAO, unidades = "in", formato = "png")
salvar_grafico(p_fig2, prefixo = paste0("097H_Tese_Percentil_Medio_Funil_", IDIOMA),
               largura = LARGURA_TEXTO, altura = ALTURA_PADRAO, unidades = "in", formato = "pdf")

# ------------------------------------------------------------------------------
# PROMOVER = TRUE (2026-09-21, "vamos corrigir o capitulo entao").
# Enquanto FALSE fica so em output/graphs/ (gitignored).
# Sec 13.7 WRITING-STYLE.md: nota com ate ~5 linhas impressas, nesta ordem --
# (1) o que cada elemento visual mostra, (2) variavel e corte, (3) metodo do
# IC, (4) link ao apendice (apendice=, automatico), (5) Source (fonte=). O
# resto (identidade, normalizacao, ressalvas, emenda 2015/2016, NA 1992-1995)
# vai para a entrada em "Extended Figure Notes" do 0603.
# ------------------------------------------------------------------------------
PROMOVER <- TRUE
if (PROMOVER) {
  SCRIPT_PATH <- here::here("posts", "percentil-medio-funil", "plot.R")
  FONTE <- if (IDIOMA == "pt") {
    paste0("IBGE --- PNAD (1992--2015) e PNAD Contínua (2016--", FIM_DADOS, ")")
  } else {
    paste0("IBGE — PNAD (1992–2015) and PNAD Contínua (2016–", FIM_DADOS, ")")
  }

  # Notas PT (2026-10-21): texto da fignote do capitulo 0202 em portugues.
  NOTA1_PT <- paste0(
    "Triângulos: índice de Wagstaff ($W$) de ter ingressado alguma vez na educação terciária, ",
    "coorte completa de 18 a 24 anos, a mesma série da Figura~\\ref{fig-wagstaff-intro}. As ",
    "outras duas séries somam exatamente esse valor em todos os anos. Círculos: a parcela da ",
    "elegibilidade, o índice de concentração da conclusão do ensino médio. Tracejado/quadrados: ",
    "a parcela da transição, a concentração do ingresso na educação terciária entre os ",
    "concluintes do ensino médio, medida nas posições de renda da coorte completa. As duas ",
    "parcelas são divididas pelo mesmo $1-\\mu$ do total, de modo que a participação de cada uma ",
    "não depende da normalização de Wagstaff; pelo mesmo motivo, os círculos diferem do índice ",
    "de Wagstaff da conclusão do ensino médio, que tem denominador próprio. O índice condicional ",
    "convencional, que reordena a renda entre os concluintes, responde a outra pergunta, não ",
    "entra nesta soma e é discutido na nota do apêndice. Faixas cinza: IC de 95\\%. Os rótulos ",
    "no topo indicam os mandatos presidenciais.")
  NOTA2_PT <- paste0(
    "Posição média ponderada, em percentis da distribuição da renda domiciliar per capita da ",
    "coorte de 18 a 24 anos, de quem concluiu o ensino médio (círculos) e de quem ingressou ",
    "alguma vez na educação terciária (triângulos); a coorte inteira está no percentil 50 por ",
    "construção. O índice de concentração de um resultado binário é o dobro da distância entre ",
    "o grupo e o percentil 50, de modo que a distância entre a linha pontilhada e os círculos é ",
    "a parcela da elegibilidade da Figura~\\ref{fig-wagstaff-decomposicao-funil}, e a distância ",
    "entre círculos e triângulos é a parcela da transição. Os rótulos no topo indicam os ",
    "mandatos presidenciais.")

  finalizar_figura(
    idioma = IDIOMA,
    plot        = p_fig1,
    fig_label   = paste0("wagstaff-decomposicao-funil", SUFIXO),
    fig_cap     = if (IDIOMA == "pt") paste0(
      "Desigualdade de renda no ingresso na educação terciária decomposta em elegibilidade e ",
      "transição, 18 a 24 anos, Brasil, 1992–", FIM_DADOS,
      " (índice de concentração de Wagstaff).") else paste0(
      "Income inequality in tertiary access decomposed into eligibility ",
      "and transition components, ages 18–24, Brazil 1992–", FIM_DADOS,
      " (Wagstaff concentration index)."),
    fonte       = FONTE,
    nota        = if (IDIOMA == "pt") NOTA1_PT else paste0(
      "Triangles: Wagstaff index ($W$) of ever having entered tertiary education, full cohort ",
      "aged 18--24, the same series as Figure~\\ref{fig-wagstaff-intro}. The two other series ",
      "sum exactly to it in every year. Circles: the eligibility component, the concentration ",
      "index of completing upper secondary. Dashed/squares: the transition component, the ",
      "concentration of tertiary entry among upper secondary completers measured on the ",
      "income ranks of the full cohort. Both components are divided by the same $1-\\mu$ as ",
      "the total. Grey bands: 95\\% CIs. Labels along top mark presidential terms."),
    apendice    = "sec-fignote-wagstaff-decomposicao-funil",
    script_path = SCRIPT_PATH,
    largura = LARGURA_TEXTO, altura = ALTURA_ALTA, unidades = "in"
  )

  finalizar_figura(
    idioma = IDIOMA,
    plot        = p_fig2,
    fig_label   = paste0("percentil-medio-funil", SUFIXO),
    fig_cap     = if (IDIOMA == "pt") paste0(
      "Percentil médio de renda dos concluintes do ensino médio e dos ingressantes na ",
      "educação terciária, 18 a 24 anos, Brasil, 1992–", FIM_DADOS, ".") else paste0(
      "Mean income percentile of upper secondary completers and tertiary ",
      "entrants, ages 18–24, Brazil 1992–", FIM_DADOS, "."),
    fonte       = FONTE,
    nota        = if (IDIOMA == "pt") NOTA2_PT else paste0(
      "Weighted mean position, in percentiles of the per-capita household income distribution ",
      "of the 18--24 cohort, of those who completed upper secondary (circles) and of those who ",
      "ever entered tertiary (triangles); the cohort as a whole sits at the 50th percentile by ",
      "construction. The concentration index of a binary outcome is twice the distance between ",
      "its group and the 50th percentile, so the gap between the dotted line and the circles is ",
      "the eligibility component of Figure~\\ref{fig-wagstaff-decomposicao-funil} and the gap ",
      "between circles and triangles is the transition component. Labels along top mark ",
      "presidential terms."),
    apendice    = "sec-fignote-wagstaff-decomposicao-funil",
    script_path = SCRIPT_PATH,
    largura = LARGURA_TEXTO, altura = ALTURA_PADRAO, unidades = "in"
  )
} else {
  cat("\nPROMOVER = FALSE: figuras em output/graphs/. Nada em final/ ou nos .qmd foi tocado.\n")
}

cat("====== 097H concluido ======\n")

