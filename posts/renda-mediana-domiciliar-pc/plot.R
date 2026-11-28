# ==============================================================================
# SCRIPT: 242_Tese_Renda_Mediana_Domiciliar.R
#
# RENDA DOMICILIAR PER CAPITA MEDIANA, BRASIL, 1992-2025, em R$ de jan/2024.
#
# REFORMULADO EM 2026-09-16 (decisao do autor, apos ler o pacote de replicacao
# de Souza & Hecksher em 4-DA-Code/2026-09_Replicacao_Souza-Hecksher/). A
# primeira versao consumia o parquet principal, e por isso herdava dele duas
# escolhas feitas para OUTRO fim (medir desigualdade de ACESSO por decil) que
# nao servem a esta figura:
#
#   (a) UNIDADE DE RENDA. O parquet usa renda FAMILIAR per capita ate 2015
#       (V4722/V4724) e DOMICILIAR de 2016 (VD5008) — decisao D21, tomada
#       porque o efeito sobre o indice de Wagstaff e de 0,0008 a 0,0063 (101).
#       Sobre a MEDIANA o efeito e de outra ordem: familia e unidade menor e
#       mais homogenea, entao a renda per capita do meio da distribuicao sobe.
#       Medido contra a serie de Souza & Hecksher (que e domiciliar em toda a
#       serie), o desvio da nossa mediana era de +8 a +10% nos anos de PNAD e
#       de +1 a +3% nos anos de PNADC — ou seja, quase todo ele era a unidade.
#       AQUI: domiciliar em TODA a serie.
#
#   (b) RENDA ZERO. O parquet aplica a D02 (renda > 0), necessaria para
#       atribuir decil, mas que para uma figura de "renda do domicilio tipico"
#       descarta justamente os domicilios sem renda. Medido: excluir os zeros
#       eleva a mediana em +4,9% (2003), +2,4% (2009) e +1,4% (2014).
#       AQUI: universo OFICIAL, com renda zero — mesma escolha que o 238 ja
#       fez para o Gini/Palma, e a mesma de Souza & Hecksher.
#
# COMO A RENDA DOMICILIAR E CONSTRUIDA (1992-2015, PNAD):
#   renda_dom_pcta = V4721 / (moradores com V0401 fora de {6,7,8})
#   V4721 = "Rendimento mensal domiciliar (exclusive o rendimento das pessoas
#   cuja condicao na unidade domiciliar era pensionista, empregado domestico
#   ou parente do empregado domestico)" — por isso o denominador coerente
#   exclui exatamente essas tres condicoes. E a mesma construcao do
#   101_Sensitivity_Renda_Familiar_vs_Domiciliar.R (de onde vem toda a
#   maquinaria de leitura do bruto abaixo, incluindo a armadilha da chave de
#   domicilio) e a mesma de Souza & Hecksher (harmoniza_pnad.R: tamdom =
#   membros com v0401 <= 5).
#   De 2016 em diante a PNADC ja entrega VD5008, que e domiciliar per capita
#   pela mesma convencao — nao ha o que reconstruir.
#
# DEFLATOR: IPCA, jan/2024 (D01) — mantido, por decisao do autor, igual ao de
#   todas as demais figuras de valor real da tese (232/233/236/220B).
#   Souza & Hecksher usam precos MEDIOS de 2024; o fator entre as duas bases e
#   1,02211 (IPCA medio-2024 / IPCA jan-2024). Para comparar numero a numero
#   com a NT 120, multiplicar esta serie por 1,02211.
#
# EMENDA 2015/2016: medida e declarada, sem reescala (decisao do autor) — ver
#   o bloco de diagnostico ao final, que recalcula o degrau na sobreposicao
#   2012-2015 com a unidade ja homogeneizada. Souza & Hecksher, ao contrario,
#   encaixam em 2012 com fator POR ESTATISTICA (0,9619 para a mediana, 1,0069
#   para a media); aqui a serie e leitura direta do dado, como nas demais.
#
# 2020-2021: PNADC visita 5 (script 022), coletada por telefone (CATI) —
#   marcador vazado, mesma ressalva de vies da versao media (hoje deprecada).
#
# RESULTADO DA REFORMULACAO (medido em 2026-09-16, secao 4b deste script, com
# a serie deles convertida para jan/2024). Desvio nosso menos deles:
#
#                                     antes (familiar, s/ zeros)   depois
#   media, toda a serie                        +2,6%                +0,2%
#   mediana, toda a serie                      +6,5%                +3,2%
#   mediana, anos de PNAD (<=2015)             +8,2%                +4,3%
#   mediana, anos de PNADC (s/ 2022)           +1,6%                +0,4%
#
# A media passou a bater praticamente na virgula, e a mediana nos anos de
# PNADC tambem. Sobra um residuo sistematico de ~4% na mediana dos anos de
# PNAD. NAO e o algoritmo de quantil: testado em 2003 e 2013, a mediana pelo
# Hmisc::wtd.quantile e pelo tipo 7 interpolado deles bate no centavo (a massa
# pontual sobre o valor mediano e de 0,02% a 0,27% da populacao, pequena
# demais para separar os dois algoritmos). A hipotese que sobra e o CONCEITO
# de renda: nos usamos V4721, o agregado domiciliar do proprio IBGE (soma de
# V4720, todas as fontes), enquanto eles reconstroem a renda somando
# componentes individuais e convertendo ausencia em zero
# (`is.na(.x) ~ 0` em harmoniza_pnad.R), o que rebaixa o meio da distribuicao.
# Isolar isso exigiria replicar a construcao deles componente a componente —
# nao feito. Registrado em 9-vers/plan/2026-08-26_Relatorio_Divergencia_...md.
#
# FONTES: 5-data/pnad_anual_raw/<ano>/ (bruto, via dicionario SAS do IBGE)
#         5-data/pnadc_consolidado_2012_2025_interview1.rds (preserva zeros)
#         output/PNADC_Visita5_2019_2022.parquet (2020-2021)
# CACHE:  output/242_serie_renda_domiciliar.rds (apagar para reextrair)
# VER TAMBEM: 101 (sensibilidade familiar x domiciliar), 238 (universo oficial
#             com zeros),
#             R/deprecated/237 (versao media, deprecada em 2026-09-16 por medir
#             renda familiar sem zeros — ver o cabecalho dela)
# ESTILO: utils/plot_theme.R
# ==============================================================================

PROMOVER <- TRUE
FORCE_REEXTRACAO <- FALSE
ANO_INICIO <- 1992L

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(readr)
  library(stringr)
  library(ggplot2)
  library(ggrepel)
  library(scales)
  library(here)
  library(Hmisc)     # wtd.quantile
  library(deflateBR)
  library(patchwork) # composicao com a faixa de governos (banner_governos)
})
source(here::here("shared-pipeline", "utils", "plot_theme.R"))
theme_set(thesis_theme())
options(scipen = 999)

BASE_DIR <- here::here("data-raw", "harmonizing-br-data")
OUTPUT_DIR <- file.path(BASE_DIR, "output")
CACHE_PNAD <- here::here("data-raw", "pnad_anual_raw")
CACHE_PNADC <- here::here("data-raw", "pnadc_consolidado_2012_2025_interview1.rds")
PQ_V5 <- file.path(OUTPUT_DIR, "PNADC_Visita5_2019_2022.parquet")
CACHE_SERIE <- file.path(OUTPUT_DIR, "242_serie_renda_domiciliar.rds")
SCRIPT_PATH <- here::here("posts", "renda-mediana-domiciliar-pc", "plot.R")
# IDIOMA (2026-10-21, mesmo esquema do 097D): FIG_IDIOMA=pt (padrao) ou en.
IDIOMA <- Sys.getenv("FIG_IDIOMA", "pt")
stopifnot(IDIOMA %in% c("pt", "en"))
TXT <- list(
  pt = list(
    y = "Renda domiciliar per capita mediana\n(R$ de jan./2024)",
    y_gini = "Índice de Gini (renda domiciliar)",
    leg_renda = "Renda mediana (eixo esquerdo)",
    leg_gini = "Índice de Gini (eixo direito)",
    big_mark = ".", dec_mark = ","
  ),
  en = list(
    y = "Median real per-capita household income\n(Jan 2024 R$)",
    y_gini = "Gini index (household income)",
    leg_renda = "Median income (left axis)",
    leg_gini = "Gini index (right axis)",
    big_mark = ",", dec_mark = "."
  )
)[[IDIOMA]]
FIG_LABEL <- paste0("renda-mediana-domiciliar-pc", if (IDIOMA == "pt") "-pt" else "")

COR_LINHA <- "#0072B2" # azul Okabe-Ito
X_EMENDA <- 2015.5     # PNAD -> PNADC
ANO_SPLICE <- 2015L    # PNAD Anual ate aqui; PNADC a partir de 2016
ANOS_VISITA5 <- c(2020L, 2021L)
FATOR_BASE_SH <- 1.02211 # jan/2024 -> medio/2024, para comparar com a NT 120

# Anos da PNAD com microdados no cache local (sem 1994/2000/2010: sem pesquisa).
ANOS_PNAD <- c(1992, 1993, 1995:1999, 2001:2009, 2011:2015)

# Rotulagem reduzida: inicio, ano-base do capitulo 2, fundo do ciclo e fim.
ANOS_ROTULO <- c(1992, 2002, 2014, 2019, 2025)

# ==============================================================================
# 1. EXTRACAO DA PNAD (1992-2015) — renda DOMICILIAR per capita, com zeros
#    Maquinaria copiada de 101_Sensitivity_Renda_Familiar_vs_Domiciliar.R e,
#    em 2026-09-16, extraida para utils/renda_domiciliar_pnad.R quando o 220B
#    passou a precisar da mesma leitura. Define extrai_pnad(ano, cache_dir).
# ==============================================================================
source(here::here("shared-pipeline", "utils", "renda_domiciliar_pnad.R"))

# ==============================================================================
# 2. SERIE (com cache)
# ==============================================================================
if (file.exists(CACHE_SERIE) && !FORCE_REEXTRACAO) {
  cat("Lendo cache da serie (", basename(CACHE_SERIE), ") — apague para reextrair.\n")
  serie <- readRDS(CACHE_SERIE)
} else {
  cat("Extraindo PNAD Anual do bruto (renda domiciliar per capita, com zeros)...\n")
  pnad <- bind_rows(lapply(ANOS_PNAD, extrai_pnad, cache_dir = CACHE_PNAD))
  pnad <- pnad %>%
    mutate(
      ref_date = as.Date(sprintf("%d-09-01", ano)),
      renda_real = deflateBR::ipca(renda_dom_pcta, ref_date, "01/2024")
    )

  cat("Lendo PNADC (VD5008 ja e domiciliar per capita; cache preserva zeros)...\n")
  pnadc <- readRDS(CACHE_PNADC) %>%
    filter(!is.na(peso), peso > 0, !is.na(renda_dom_pcta), ano > ANO_SPLICE,
           !(ano %in% ANOS_VISITA5)) %>%
    select(ano, renda_dom_pcta, peso) %>%
    mutate(
      ref_date = as.Date(sprintf("%d-06-15", ano)),
      renda_real = deflateBR::ipca(renda_dom_pcta, ref_date, "01/2024")
    )

  cat("Lendo PNADC visita 5 (2020-2021)...\n")
  v5 <- if (file.exists(PQ_V5)) {
    read_parquet(PQ_V5) %>%
      filter(ano %in% ANOS_VISITA5, !is.na(renda_dom_pcta), !is.na(peso), peso > 0) %>%
      select(ano, renda_dom_pcta, peso) %>%
      mutate(
        ref_date = as.Date(sprintf("%d-06-15", ano)),
        renda_real = deflateBR::ipca(renda_dom_pcta, ref_date, "01/2024")
      )
  } else {
    cat("  AVISO: visita 5 ausente — rode 022_PNADC_Visita5_2020_2021.R\n")
    NULL
  }

  # Sobreposicao 2012-2015 guardada para o diagnostico da emenda (secao 4).
  cat("Lendo PNADC 2012-2015 (so para medir o degrau da emenda)...\n")
  overlap <- readRDS(CACHE_PNADC) %>%
    filter(!is.na(peso), peso > 0, !is.na(renda_dom_pcta), ano %in% 2012:2015) %>%
    select(ano, renda_dom_pcta, peso) %>%
    mutate(
      ref_date = as.Date(sprintf("%d-06-15", ano)),
      renda_real = deflateBR::ipca(renda_dom_pcta, ref_date, "01/2024")
    )

  agrega <- function(d, fonte) {
    d %>%
      group_by(ano) %>%
      summarise(
        mediana = as.numeric(wtd.quantile(renda_real, weights = peso,
                                          probs = 0.5, normwt = FALSE, na.rm = TRUE)),
        media = weighted.mean(renda_real, peso, na.rm = TRUE),
        pct_zero = 100 * weighted.mean(renda_real == 0, peso, na.rm = TRUE),
        n = n(), .groups = "drop"
      ) %>%
      mutate(fonte = fonte)
  }

  # Trava: nenhum ano da PNAD pode ter caido fora em silencio.
  anos_lidos <- sort(unique(pnad$ano))
  faltando <- setdiff(ANOS_PNAD, anos_lidos)
  if (length(faltando) > 0) {
    stop(sprintf("Anos da PNAD nao extraidos: %s — conferir localiza()/dicionario",
                 paste(faltando, collapse = ", ")))
  }

  serie <- list(
    principal = bind_rows(
      agrega(pnad, "PNAD Anual") %>% mutate(visita5 = FALSE),
      agrega(pnadc, "PNAD Contínua") %>% mutate(visita5 = FALSE),
      if (!is.null(v5)) agrega(v5, "PNAD Contínua") %>% mutate(visita5 = TRUE)
    ) %>% arrange(ano),
    overlap_pnadc = agrega(overlap, "PNAD Contínua")
  )
  saveRDS(serie, CACHE_SERIE)
  cat("Cache gravado:", CACHE_SERIE, "\n")
}

df <- serie$principal %>%
  filter(ano >= ANO_INICIO) %>%
  arrange(ano) %>%
  mutate(seg = cumsum(c(1L, as.integer(diff(ano) > 1L))))

max_ano <- max(df$ano)
anos_disp <- df$ano

cat("\nSerie de renda DOMICILIAR per capita (R$ jan/2024), universo oficial:\n")
print(as.data.frame(df %>% transmute(ano, fonte, mediana = round(mediana, 0),
                                     media = round(media, 0),
                                     pct_zero = round(pct_zero, 2))),
      row.names = FALSE)

# ==============================================================================
# 3. FIGURA
# ==============================================================================
y_top <- max(df$mediana)
y_min <- min(df$mediana)
rot <- df %>% filter(ano %in% ANOS_ROTULO)

# GINI NO EIXO DIREITO (2026-10-21, pedido do autor: "incluir o Gini como na
# figura da introducao"). Mesma serie oficial do painel B do 097D, lida do
# cache do 238 (validada contra o IBGE); nao recalcula. Mesma transformacao
# linear do 097D, no sentido inverso: o intervalo [min, max] do Gini e levado
# ao [min, max] da mediana, para as duas series ocuparem a mesma faixa
# vertical. Cor e marcadores tambem os do 097D (verde da PALETA_QUALITATIVA,
# vazados em 2020-2021 retroponderados).
SERIE_GINI_PATH <- file.path(OUTPUT_DIR, "238_serie_desigualdade_oficial.rds")
if (!file.exists(SERIE_GINI_PATH)) {
  stop("Serie oficial de Gini ausente. Rode antes: R/02_validation/238_Serie_Desigualdade_Oficial.R")
}
COR_GINI <- PALETA_QUALITATIVA[3]
gini <- readRDS(SERIE_GINI_PATH)$oficial %>%
  select(ano, gini, retroponderado) %>%
  filter(ano >= ANO_INICIO, ano <= max_ano) %>%
  arrange(ano) %>%
  mutate(seg = cumsum(c(1L, as.integer(diff(ano) > 1L))))
esc_b <- diff(range(df$mediana)) / diff(range(gini$gini))
esc_a <- min(df$mediana) - esc_b * min(gini$gini)
gini <- gini %>% mutate(y_plot = esc_a + esc_b * gini)
LBL_SERIE <- c(renda = TXT$leg_renda, gini = TXT$leg_gini)
COR_SERIE <- c(renda = COR_LINHA, gini = COR_GINI)

p <- ggplot(df, aes(x = ano, y = mediana, group = seg)) +
  linhas_transicao_gov() +
  annotate("segment",
    x = X_EMENDA, xend = X_EMENDA,
    y = y_min * 0.93, yend = y_top * 1.02,
    colour = "#9A9A9A", linewidth = 0.4
  ) +
  geom_line(data = gini, aes(y = y_plot, colour = "gini"), linewidth = 0.85) +
  geom_point(data = filter(gini, !retroponderado), aes(y = y_plot, colour = "gini"),
             shape = 17, size = 1.5) +
  geom_point(data = filter(gini, retroponderado), aes(y = y_plot, colour = "gini"),
             fill = "white", shape = 24, size = 1.7, stroke = 0.7) +
  geom_line(aes(colour = "renda"), linewidth = 0.85) +
  geom_point(data = ~ filter(.x, !visita5), aes(colour = "renda"), size = 1.3) +
  geom_point(
    data = ~ filter(.x, visita5), aes(colour = "renda"),
    fill = "white", shape = 21, size = 1.7, stroke = 0.7
  ) +
  scale_colour_manual(name = NULL, values = COR_SERIE, labels = LBL_SERIE,
                      breaks = c("renda", "gini")) +
  guides(colour = guide_legend(override.aes = list(shape = c(16, 17), size = 1.8))) +
  geom_text_repel(
    data = rot,
    aes(label = format(round(mediana), big.mark = TXT$big_mark, trim = TRUE)),
    size = 7.2 / .pt, family = THESIS_FONT, colour = "#333333",
    seed = 42, nudge_y = 0.06 * y_top,
    min.segment.length = 0.08, segment.size = 0.25,
    segment.colour = "#AAAAAA", box.padding = 0.25, point.padding = 0.35,
    max.overlaps = Inf
  ) +
  scale_x_anos_tese(anos = anos_disp, expand = expansion(add = c(1.0, 1.0))) +
  scale_y_continuous(
    breaks = scales::breaks_pretty(n = 6),
    labels = function(x) paste0("R$ ", format(x, big.mark = TXT$big_mark, trim = TRUE)),
    sec.axis = sec_axis(
      ~ (. - esc_a) / esc_b, name = TXT$y_gini,
      breaks = seq(0.48, 0.64, 0.02),
      labels = function(x) formatC(x, format = "f", digits = 2, decimal.mark = TXT$dec_mark)
    )
  ) +
  coord_cartesian(ylim = c(y_min * 0.88, y_top * 1.10), clip = "off") +
  labs(x = NULL, y = TXT$y) +
  theme(
    legend.position    = "bottom",
    legend.text        = element_text(size = 8),
    legend.key.size    = unit(0.7, "lines"),
    legend.margin      = margin(0, 0, 0, 0),
    axis.title.y       = element_text(size = 8.5, colour = COR_LINHA),
    axis.title.y.right = element_text(size = 8.5, colour = COR_GINI),
    axis.text          = element_text(size = 8),
    panel.grid.major.x = element_blank(),
    plot.margin        = margin(0, 8, 4, 4)
  )

escala_x_gov <- scale_x_anos_tese(
  anos = anos_disp,
  expand = expansion(add = c(1.0, 1.0))
)
p_banner <- banner_governos(
  fim_dados = max_ano, ini_dados = min(anos_disp),
  scale_x = escala_x_gov
)
p <- p_banner / p + patchwork::plot_layout(heights = c(1, 11))

# 3,90 -> 4,30 (2026-10-21): a legenda do Gini embaixo do painel tomaria
# altura da area de plotagem.
ALTURA_FIG <- 4.30
salvar_grafico(p,
  prefixo = paste0("242_Tese_Renda_Mediana_Domiciliar_", IDIOMA),
  largura = LARGURA_TEXTO, altura = ALTURA_FIG, formato = "png"
)
salvar_grafico(p,
  prefixo = paste0("242_Tese_Renda_Mediana_Domiciliar_", IDIOMA),
  largura = LARGURA_TEXTO, altura = ALTURA_FIG, formato = "pdf"
)

# ==============================================================================
# 4. DIAGNOSTICO DA EMENDA — agora com a unidade homogenea nos dois lados
# ==============================================================================
emenda <- df %>%
  filter(fonte == "PNAD Anual", ano %in% 2012:2015) %>%
  select(ano, pnad_mediana = mediana, pnad_media = media) %>%
  inner_join(
    serie$overlap_pnadc %>% select(ano, pnadc_mediana = mediana, pnadc_media = media),
    by = "ano"
  ) %>%
  mutate(
    dif_mediana_pct = 100 * (pnadc_mediana / pnad_mediana - 1),
    dif_media_pct = 100 * (pnadc_media / pnad_media - 1)
  )
cat("\nDEGRAU DA EMENDA (sobreposicao 2012-2015, unidade domiciliar nos dois lados):\n")
print(as.data.frame(emenda %>% mutate(across(where(is.numeric), ~ round(.x, 1)))),
      row.names = FALSE)
cat(sprintf("  Media dos 4 anos — mediana: %+.1f%% | media: %+.1f%%\n",
            mean(emenda$dif_mediana_pct), mean(emenda$dif_media_pct)))
cat("  (Souza & Hecksher medem -2,3% na mediana no mesmo teste; o fator de\n")
cat("   encaixe por estatistica que eles aplicam em 2012 e 0,9619.)\n")

# ==============================================================================
# 4b. VALIDACAO CONTRA SOUZA & HECKSHER (pacote de replicacao versionado)
#     A serie deles esta em precos MEDIOS de 2024; convertida aqui para
#     jan/2024 pelo fator acima, para a comparacao ser numero a numero.
# ==============================================================================
SH_RENDA <- here::here("data-raw", "Souza-Hecksher", "renda.csv")
if (file.exists(SH_RENDA)) {
  sh <- read.csv(SH_RENDA, fileEncoding = "UTF-8-BOM") %>%
    filter(fonte == "microdados", renda == "r_tot_hab", survey == "PNAD+PNADC") %>%
    transmute(ano, sh_mediana = p50 / FATOR_BASE_SH, sh_media = media / FATOR_BASE_SH)
  val <- df %>%
    inner_join(sh, by = "ano") %>%
    mutate(dif_mediana = 100 * (mediana / sh_mediana - 1),
           dif_media = 100 * (media / sh_media - 1))
  cat("\nVALIDACAO vs Souza & Hecksher (NT 120), mesma base de precos:\n")
  print(as.data.frame(val %>% transmute(ano,
    nossa_mediana = round(mediana, 0), sh_mediana = round(sh_mediana, 0),
    dif_mediana = round(dif_mediana, 1), dif_media = round(dif_media, 1))),
    row.names = FALSE)
  cat(sprintf("  Desvio medio — mediana: %+.1f%% | media: %+.1f%%\n",
              mean(val$dif_mediana), mean(val$dif_media)))
  cat(sprintf("  So PNAD (<=2015): mediana %+.1f%% | so PNADC (>=2016, sem 2022): %+.1f%%\n",
              mean(val$dif_mediana[val$ano <= 2015]),
              mean(val$dif_mediana[val$ano >= 2016 & val$ano != 2022])))
} else {
  cat("\n(pacote de replicacao de Souza & Hecksher ausente — validacao pulada)\n")
}

cat(sprintf("\nPara comparar com a NT 120 (precos medios de 2024), multiplicar por %.5f:\n",
            FATOR_BASE_SH))
print(as.data.frame(df %>% filter(ano %in% c(1995, 2003, 2014, 2019, 2024)) %>%
  transmute(ano, jan2024 = round(mediana, 0),
            medio2024 = round(mediana * FATOR_BASE_SH, 0))), row.names = FALSE)

# ==============================================================================
# 5. PROMOCAO (so a pedido do autor)
# ==============================================================================
if (PROMOVER) {
  finalizar_figura(
    plot = p,
    fig_label = FIG_LABEL,
    fig_cap = if (IDIOMA == "pt") paste0(
      "Mediana da renda domiciliar per capita real e \u00edndice de Gini, Brasil, ",
      ANO_INICIO, "\u2013", max_ano, "."
    ) else paste0(
      "Median real per-capita household income and Gini index, Brazil, ",
      ANO_INICIO, "\u2013", max_ano, "."
    ),
    fonte = if (IDIOMA == "pt") paste0(
      "IBGE --- PNAD (", ANO_INICIO, "--2015) e PNAD ",
      "Cont\\'{\\i}nua (2016--", max_ano, "), harmoniza\u00e7\u00e3o pr\u00f3pria"
    ) else paste0(
      "IBGE --- PNAD (", ANO_INICIO, "--2015) and PNAD ",
      "Cont\\'{\\i}nua (2016--", max_ano, "), own harmonization"
    ),
    # Texto do autor (capitulo 0202 PT, 2026-09-16): sem a comparacao
    # mediana/media e sem a citacao a Souza-Hecksher, que fica so no apendice.
    # 2026-10-21: frase do Gini acrescentada (mesma serie do 097D).
    nota = if (IDIOMA == "pt") paste0(
      "Azul (eixo esquerdo): mediana ponderada da renda domiciliar per capita ",
      "real da popula\u00e7\u00e3o como um todo, deflacionada pelo IPCA a pre\u00e7os de ",
      "janeiro de 2024. A renda \u00e9 sempre medida per capita no domic\u00edlio, e os ",
      "domic\u00edlios sem renda declarada s\u00e3o mantidos, conforme a conven\u00e7\u00e3o das ",
      "estat\u00edsticas oficiais. Verde (eixo direito): \u00edndice de Gini da renda ",
      "domiciliar per capita, a mesma s\u00e9rie oficial do IBGE do painel B da ",
      "Figura~\\ref{fig-wagstaff-intro}. As linhas s\u00e3o interrompidas nos anos ",
      "sem pesquisa (1994, 2000 e 2010); os marcadores vazados de 2020 e 2021 ",
      "v\u00eam da PNAD Cont\\'{\\i}nua do per\u00edodo da pandemia, coletada sobretudo ",
      "por telefone, que, segundo a literatura, subenumera a renda dos mais ",
      "pobres. A linha vertical cont\u00ednua marca a passagem da PNAD para a PNAD ",
      "Cont\\'{\\i}nua; o degrau nesse ponto \u00e9 medido no ap\u00eandice e n\u00e3o \u00e9 corrigido."
    ) else paste0(
      "Weighted median of real per-capita household income for the ",
      "population as a whole. Deflated by the IPCA to January 2024 prices. ",
      "Income is measured per capita within the household throughout, and ",
      "households reporting no income are retained, so the series follows ",
      "the convention of the official statistics. The line is interrupted in ",
      "years without a survey (1994, 2000 and 2010); the hollow markers for ",
      "2020 and 2021 come from the fifth visit of PNAD Cont\\'{\\i}nua, ",
      "collected mostly by telephone, which under-enumerates income among the ",
      "poorest. The solid vertical rule marks the change from PNAD to PNAD ",
      "Cont\\'{\\i}nua; the step at that point is measured in the appendix ",
      "and is not rescaled away."
    ),
    apendice = "sec-fignote-renda-mediana-domiciliar-pc",
    script_path = SCRIPT_PATH,
    largura = LARGURA_TEXTO, altura = ALTURA_FIG, unidades = "in"
  )
} else {
  cat("\nPROMOVER = FALSE: rascunho em graphs/.\n")
}

cat("\n===== 242_Tese_Renda_Mediana_Domiciliar concluido =====\n")
