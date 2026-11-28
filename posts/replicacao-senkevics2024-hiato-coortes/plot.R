# ==============================================================================
# 070_Fig_Comparativo_Coortes.R
# ==============================================================================
# Poe as quatro coortes na mesma figura, que e o que permite ler a MUDANCA em
# vez de comparar quatro figuras de memoria.
#
# ISTO E HEALY, nao um desvio dele. Pequenos multiplos sao o rank 2 da
# hierarquia de Cleveland & McGill reproduzida em socviz cap. 1 ("posicao em
# escalas identicas mas nao alinhadas") — logo abaixo do otimo, muito acima da
# area (rank 5) em que a figura original poe o peso da celula.
#
# Duas decisoes de desenho, ambas com base no cap. 1:
#   - Coorte e dado ORDENADO, entao vai em paleta SEQUENCIAL, nao qualitativa.
#   - Coorte entra como COR dentro do painel (e nao como faceta) porque a
#     pergunta e sobre a mudanca: assim o deslocamento entre coortes e lido
#     como distancia entre curvas, no mesmo eixo, em vez de exigir que o leitor
#     compare posicoes entre paineis distintos.
#
# INTERVALOS DE CONFIANCA (cap. 6, diretriz 2: "mostre intervalos de confianca").
# O modelo e saturado, entao P_chapeu e a propria proporcao observada da celula
# e o IC sai direto da contagem, sem reajustar nada. Usamos Wilson, que se
# comporta bem em proporcoes proximas de 0 e 1 — e ha muitas aqui.
#
# LIMITE DECLARADO: o IC cobre incerteza AMOSTRAL. Nao cobre o ruido de
# privacidade diferencial, que e adicional. Com row_loss = 0 em todas as
# consultas ele e pequeno, mas nas celulas magras (1D no decil 10 de
# desempenho, por exemplo) nao e desprezivel.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(purrr)
  library(ggplot2)
  library(patchwork)
})

# OPEN DATA ANALYSIS: PROMOVER passa a valer TRUE por padrao (na dissertacao, FALSE),
# para que a figura saia em output/figures/<fig-label>[-pt]/ sem variavel de ambiente.
source(here::here("shared-pipeline", "utils", "plot_theme.R"))
theme_set(thesis_theme())

# IDIOMA (2026-10-20): FIG_IDIOMA=pt ou en; o sufixo vai no nome do arquivo.
IDIOMA <- Sys.getenv("FIG_IDIOMA", "pt")
stopifnot(IDIOMA %in% c("pt", "en"))
tr <- function(pt, en) if (IDIOMA == "pt") pt else en
PCT <- if (IDIOMA == "pt") scales::percent_format(accuracy = 1, decimal.mark = ",") else scales::percent_format(accuracy = 1)

# ODA: as matrizes agregadas (Tier B, redistribuidas) ficam em data/ do post.
RAIZ <- here::here("posts", "replicacao-senkevics2024-hiato-coortes", "data")
COORTES <- c(2012, 2014, 2017, 2019)
DIR_FIG <- here::here("output", "graphs", "replicacao-senkevics2024")

# ------------------------------------------------------------------------------
# 1. Carregar as matrizes das quatro coortes
# ------------------------------------------------------------------------------
# col_types explicito: "1D"/"10D" viram numero se o readr adivinhar.
matriz <- map_dfr(COORTES, function(ano) {
  f <- file.path(RAIZ, sprintf("coorte_%d_030_matriz_final.csv", ano))
  if (!file.exists(f)) stop("Falta a matriz da coorte ", ano, ": rode o 030 com COORTE_ANO=", ano)
  read_csv(f, col_types = cols(
    income_D = col_character(), performance = col_character(),
    choice = col_character(), n = col_double()
  )) %>% mutate(coorte = ano)
})

NIVEIS_D <- paste0(1:10, "D")

# ------------------------------------------------------------------------------
# 2. P com intervalo de Wilson, e I, para os decis extremos de renda
# ------------------------------------------------------------------------------
wilson <- function(x, n, z = 1.96) {
  p <- x / n
  d <- 1 + z^2 / n
  centro <- (p + z^2 / (2 * n)) / d
  meio <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / d
  list(lo = pmax(0, centro - meio), hi = pmin(1, centro + meio))
}

base <- matriz %>%
  filter(income_D %in% c("1D", "10D")) %>%
  group_by(coorte, income_D, performance) %>%
  mutate(n_cel = sum(n)) %>%
  ungroup() %>%
  mutate(
    P = n / n_cel,
    lo = wilson(n, n_cel)$lo,
    hi = wilson(n, n_cel)$hi,
    performance_num = match(performance, NIVEIS_D),
    destino = factor(
      recode(choice,
        "No Access" = tr("Sem acesso", "No access"), "Public" = tr("Setor público", "Public sector"), "Private" = tr("Setor privado", "Private sector")
      ),
      levels = c(tr("Sem acesso", "No access"), tr("Setor público", "Public sector"), tr("Setor privado", "Private sector"))
    ),
    estrato = factor(income_D,
      levels = c("1D", "10D"),
      labels = c(tr("1º decil de renda (mais pobres)", "1st income decile (poorest)"), tr("10º decil de renda (mais ricos)", "10th income decile (richest)"))
    ),
    coorte_f = factor(coorte, levels = COORTES)
  )

# I: composicao do decil de renda ao longo do desempenho, por coorte.
composicao <- base %>%
  filter(choice == "No Access") %>%
  group_by(coorte_f, estrato) %>%
  mutate(I = n_cel / sum(n_cel)) %>%
  ungroup() %>%
  select(coorte_f, estrato, performance_num, I)

stopifnot(all(abs(
  composicao %>% group_by(coorte_f, estrato) %>% summarise(s = sum(I), .groups = "drop") %>% pull(s)
) - 1 < 1e-9))

CORES_COORTE <- .paleta_sequencial_hcl(6)[c(5, 4, 3, 1)] # claro -> escuro = antigo -> recente

# ------------------------------------------------------------------------------
# 3. Figura 1 — a mudanca no efeito direto, com IC
# ------------------------------------------------------------------------------
f1 <- ggplot(base, aes(
  x = performance_num, y = P,
  colour = coorte_f, fill = coorte_f, group = coorte_f
)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.18, colour = NA) +
  geom_line(linewidth = 0.5) +
  facet_grid(destino ~ estrato) +
  scale_colour_manual(values = CORES_COORTE, name = tr("Coorte", "Cohort")) +
  scale_fill_manual(values = CORES_COORTE, guide = "none") +
  scale_x_continuous(breaks = 1:10, minor_breaks = NULL) +
  scale_y_continuous(labels = PCT, minor_breaks = NULL) +
  coord_cartesian(ylim = c(0, 0.9)) +
  labs(x = tr("Decil de desempenho no ENEM", "ENEM performance decile"), y = tr("Probabilidade prevista", "Predicted probability")) +
  theme(legend.position = "top")

salvar_grafico(f1,
  prefixo = paste0("070_Fig_Coortes_Probabilidades_", IDIOMA),
  largura = LARGURA_TEXTO, altura = 6.2, dir = DIR_FIG, formato = "png"
)
salvar_grafico(f1,
  prefixo = paste0("070_Fig_Coortes_Probabilidades_", IDIOMA),
  largura = LARGURA_TEXTO, altura = 6.2, dir = DIR_FIG, formato = "pdf"
)

# ------------------------------------------------------------------------------
# 4. Figura 2 — a mudanca no efeito composicao (o que estava na area da bolha)
# ------------------------------------------------------------------------------
f2 <- ggplot(composicao, aes(
  x = performance_num, y = I,
  colour = coorte_f, group = coorte_f
)) +
  geom_line(linewidth = 0.5) +
  geom_point(size = 1.1) +
  facet_wrap(~estrato) +
  scale_colour_manual(values = CORES_COORTE, name = tr("Coorte", "Cohort")) +
  scale_x_continuous(breaks = 1:10, minor_breaks = NULL) +
  scale_y_continuous(labels = PCT, minor_breaks = NULL) +
  labs(
    x = tr("Decil de desempenho no ENEM", "ENEM performance decile"),
    y = tr("Composição (parcela do decil de renda)", "Composition (share of income decile)")
  ) +
  theme(legend.position = "top")

salvar_grafico(f2,
  prefixo = paste0("070_Fig_Coortes_Composicao_", IDIOMA),
  largura = LARGURA_TEXTO, altura = 3.4, dir = DIR_FIG, formato = "png"
)

# ------------------------------------------------------------------------------
# 5. O numero que resume: o hiato 1D-10D no "sem acesso", por decil e coorte
# ------------------------------------------------------------------------------
hiato <- base %>%
  filter(choice == "No Access") %>%
  # Pivotar pela coluna ORIGINAL income_D ("1D"/"10D"), nao pelo rotulo bonito.
  # Duas armadilhas ja pagas aqui: renomear por posicao atinge performance_num,
  # e grepl("^1", ...) casa tanto com "1o decil" quanto com "10o decil".
  select(coorte_f, income_D, performance_num, P) %>%
  tidyr::pivot_wider(names_from = income_D, values_from = P) %>%
  mutate(hiato = `1D` - `10D`)

f3 <- ggplot(hiato, aes(x = performance_num, y = hiato, colour = coorte_f, group = coorte_f)) +
  geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.3) +
  scale_colour_manual(values = CORES_COORTE, name = tr("Coorte", "Cohort")) +
  scale_x_continuous(breaks = 1:10, minor_breaks = NULL) +
  scale_y_continuous(labels = PCT, minor_breaks = NULL) +
  labs(
    x = tr("Decil de desempenho no ENEM", "ENEM performance decile"),
    y = tr("Hiato de não acesso\n(1º decil − 10º decil)", "No-access gap\n(1st decile − 10th decile)")
  ) +
  theme(legend.position = "top")

# PROMOVER=TRUE grava so a figura do hiato em final/ (2026-10-20, escolhida
# pelo autor para o apendice: e a unica que carrega 2014 e 2017).
if (!as.logical(Sys.getenv("PROMOVER", "TRUE"))) {
  salvar_grafico(f3,
    prefixo = paste0("070_Fig_Coortes_Hiato_", IDIOMA),
    largura = LARGURA_TEXTO, altura = 3.4, dir = DIR_FIG, formato = "png"
  )
} else {
  finalizar_figura(
    plot = f3,
    fig_label = paste0("replicacao-senkevics2024-hiato-coortes", if (IDIOMA == "pt") "-pt" else ""),
    fig_cap = tr(
      paste(
        "Diferença na probabilidade de não acesso à educação terciária entre o",
        "1º e o 10º decil de renda, por decil de desempenho no ENEM, Brasil,",
        "coortes de concluintes do ensino médio de 2012, 2014, 2017 e 2019."
      ),
      paste(
        "Gap in the probability of no access to tertiary education between the",
        "1st and 10th income deciles, by ENEM performance decile, Brazil,",
        "secondary-school cohorts of 2012, 2014, 2017 and 2019."
      )
    ),
    nota = tr(
      paste(
        "Cada ponto é a probabilidade de não ingressar na educação terciária em até",
        "cinco anos no 1º decil de renda familiar per capita menos a do 10º decil,",
        "no mesmo decil de desempenho no ENEM, para cada coorte (cor; mais escuro",
        "= mais recente). Mesmo desenho, vínculo e divergências da figura das",
        "coortes de 2012 e 2019; decis calculados dentro de cada coorte. Detalhes no"
      ),
      paste(
        "Each point is the probability of not entering tertiary education within",
        "five years in the 1st per-capita family income decile minus that in the",
        "10th, in the same ENEM performance decile, for each cohort (colour;",
        "darker = more recent). Same design, linkage and departures as the 2012",
        "and 2019 cohort figure; deciles computed within each cohort. Details in"
      )
    ),
    fonte = tr(
      "INEP --- Censo Escolar, ENEM e Censo da Educação Superior, vinculados por CPF mascarado via SEDAP+",
      "INEP --- Censo Escolar, ENEM and Censo da Educação Superior, linked by masked CPF via SEDAP+"
    ),
    apendice = "sec-fignote-replicacao-senkevics2024-quatro-coortes",
    script_path = here::here("posts", "replicacao-senkevics2024-hiato-coortes", "plot.R"),
    largura = LARGURA_TEXTO, altura = 3.4
  )
}

cat("\n=== Hiato de nao-acesso por coorte (pontos percentuais) ===\n")
print(as.data.frame(
  hiato %>%
    filter(performance_num %in% c(1, 5, 10)) %>%
    mutate(hiato = round(100 * hiato, 1)) %>%
    tidyr::pivot_wider(
      id_cols = coorte_f, names_from = performance_num,
      values_from = hiato, names_prefix = "decil_"
    )
))

cat("\n[OK] 070 concluido.\n")
