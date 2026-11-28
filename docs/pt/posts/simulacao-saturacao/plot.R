# ==============================================================================
# 02_simulacao_saturacao.R
# Simulacao didatica estendida: a mesma expansao do 01_simulacao_razao_chance.R
# (razao de chance fixa em 8 entre o 10o e o 1o decil, periodos 0 a 20) segue
# depois que o 10o decil se aproxima da saturacao (periodos 20 a 35). A partir
# dai a taxa do 10o decil desacelera, a do 1o continua no mesmo ritmo em
# log-odds, e a razao de chance cai.
# Figura do texto principal do capitulo 0201 (sec-p2v2-mmi), so o painel de
# taxas com a razao de chance no eixo da direita.
# Nao usa dados: todos os valores sao simulados.
# OPEN DATA ANALYSIS: copia do script da dissertacao com uma chave de idioma.
# FIG_IDIOMA=pt (padrao) desenha a figura da dissertacao, e FIG_IDIOMA=en a
# traduz. So o texto muda. Saida em output/figures/<fig-label>[-pt]/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "plot_theme.R"))
theme_set(thesis_theme())
IDIOMA <- Sys.getenv("FIG_IDIOMA", "pt")
stopifnot(IDIOMA %in% c("pt", "en"))
TR <- function(pt, en) if (IDIOMA == "pt") pt else en
SUFIXO <- if (IDIOMA == "pt") "-pt" else ""

# Parametros da simulacao -------------------------------------------------------
razao_chance <- 8 # razao de chance fixa na primeira fase
taxa_ricos_ini <- 0.20
taxa_ricos_fase1 <- 0.80 # taxa do 10o decil no fim da primeira fase
n_fase1 <- 20 # periodos com razao de chance constante
n_total <- 35 # periodos no total
k_saturacao <- 8 # quanto maior, mais lenta a desaceleracao do 10o decil

logit <- function(p) log(p / (1 - p))
inv_logit <- function(x) 1 / (1 + exp(-x))

passo <- (logit(taxa_ricos_fase1) - logit(taxa_ricos_ini)) / n_fase1
t <- 0:n_total

# Fase 1: deslocamento comum no log-odds. Fase 2: o log-odds do 10o decil
# desacelera de forma suave (sem quebra na derivada em t = 20) e tende a um
# teto; o do 1o decil continua com o mesmo passo.
lo_ricos <- ifelse(
  t <= n_fase1,
  logit(taxa_ricos_ini) + passo * t,
  logit(taxa_ricos_fase1) + passo * k_saturacao * (1 - exp(-(t - n_fase1) / k_saturacao))
)
lo_pobres <- logit(taxa_ricos_ini) - log(razao_chance) + passo * t

sim <- data.frame(periodo = t, ricos = inv_logit(lo_ricos), pobres = inv_logit(lo_pobres))
sim$razao <- (sim$ricos / (1 - sim$ricos)) / (sim$pobres / (1 - sim$pobres))
stopifnot(all(abs(sim$razao[sim$periodo <= n_fase1] - razao_chance) < 1e-9))
stopifnot(all(diff(sim$razao[sim$periodo >= n_fase1]) < 0))

rotulos <- TR(c("10º decil (mais rico)", "1º decil (mais pobre)"),
              c("10th decile (richest)", "1st decile (poorest)"))
cores <- setNames(PALETA_QUALITATIVA[c(4, 5)], rotulos)
d <- rbind(
  data.frame(periodo = sim$periodo, valor = 100 * sim$ricos, grupo = rotulos[1]),
  data.frame(periodo = sim$periodo, valor = 100 * sim$pobres, grupo = rotulos[2])
)
d$grupo <- factor(d$grupo, levels = rotulos)

fator_rc <- 5 # razao de chance 0-20 no eixo da direita = 0-100 no da esquerda

fig <- ggplot(d, aes(periodo, valor, colour = grupo)) +
  annotate("rect",
    xmin = n_fase1, xmax = n_total, ymin = -Inf, ymax = Inf,
    fill = "grey92", colour = NA
  ) +
  annotate("text",
    x = n_fase1 / 2, y = 100, label = TR("Razão de chance constante", "Constant odds ratio"),
    size = 2.9, family = THESIS_FONT, colour = "grey35"
  ) +
  annotate("text",
    x = (n_fase1 + n_total) / 2, y = 100, label = TR("10º decil perto da saturação", "10th decile near saturation"),
    size = 2.9, family = THESIS_FONT, colour = "grey35"
  ) +
  geom_line(
    data = sim, aes(periodo, razao * fator_rc), inherit.aes = FALSE,
    linewidth = 0.6, linetype = "dashed", colour = PALETA_QUALITATIVA[8]
  ) +
  annotate("text",
    x = n_total, y = tail(sim$razao, 1) * fator_rc, label = TR("Razão de chance (eixo da direita)", "Odds ratio (right axis)"),
    hjust = 1, vjust = 1.8, size = 2.9, family = THESIS_FONT, colour = PALETA_QUALITATIVA[8]
  ) +
  geom_line(linewidth = 0.8) +
  # rotulos em areas livres: o do 10o decil acima e a esquerda da linha, o do
  # 1o decil abaixo dela, ambos longe da razao de chance
  geom_text(
    data = d[d$periodo == 11 & d$grupo == rotulos[1], ], aes(label = grupo),
    hjust = 1, vjust = -1.2, size = 2.9, family = THESIS_FONT, show.legend = FALSE
  ) +
  geom_text(
    data = d[d$periodo == 14 & d$grupo == rotulos[2], ], aes(label = grupo),
    hjust = 0, vjust = 1.8, size = 2.9, family = THESIS_FONT, show.legend = FALSE
  ) +
  scale_x_continuous(
    breaks = seq(0, n_total, 5), limits = c(0, n_total),
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  scale_y_continuous(
    limits = c(0, 103), breaks = seq(0, 100, 25),
    sec.axis = sec_axis(~ . / fator_rc, name = TR("Razão de chance", "Odds ratio"), breaks = seq(0, 20, 4))
  ) +
  scale_colour_manual(values = cores, guide = "none") +
  labs(x = TR("Período da expansão (simulado)", "Expansion period (simulated)"), y = TR("Taxa de acesso (%)", "Access rate (%)"))

# ── LEGENDA / DRAFT PARA O QUARTO ────────────────────────────────────────────
# fig-cap: "Simulação didática: taxas de acesso de dois decis de renda e razão de chance entre eles, antes e depois da saturação do decil mais rico."
# fig-label: fig-simulacao-saturacao
# Nota metodológica (bloco fignote no .qmd):
#   "Valores hipotéticos. Até o período 20, a razão de chance fica fixa em 8;
#    depois, o 10º decil desacelera perto do teto, o 1º segue no mesmo ritmo e
#    a razão de chance cai."
# Variáveis-chave: nenhuma (simulação)
# Referência cruzada no texto: @fig-simulacao-saturacao (¶M2 e ¶M3 do 0201)
# Dimensões: LARGURA_TEXTO × ALTURA_PADRAO  (6.27 × 3.80 in, 300 dpi)
# Paleta: PALETA_QUALITATIVA (4 = 10º decil, 5 = 1º decil, 8 = razão de chance)
# ─────────────────────────────────────────────────────────────────────────────
salvar_grafico(fig, paste0("Simulacao_Saturacao_", IDIOMA),
  largura = LARGURA_TEXTO, altura = ALTURA_PADRAO, formato = "png"
)

# ── LEGENDA / DRAFT PARA O QUARTO ────────────────────────────────────────────
# (mesmo bloco acima; versão promovida para 6-images-tables/final/)
# fig-label: fig-simulacao-saturacao
# Dimensões: LARGURA_TEXTO × ALTURA_PADRAO  (6.27 × 3.80 in, 300 dpi)
# Paleta: PALETA_QUALITATIVA
# ─────────────────────────────────────────────────────────────────────────────
finalizar_figura(
  plot = fig,
  fig_label = paste0("simulacao-saturacao", SUFIXO),
  fig_cap = TR("Simulação didática: taxas de acesso de dois decis de renda e razão de chance entre eles, antes e depois da saturação do decil mais rico.",
               "Didactic simulation: access rates of two income deciles and the odds ratio between them, before and after the richest decile approaches saturation."),
  nota = if (IDIOMA == "en") paste0(
    "Hypothetical values, no observed data. Up to period 20, the expansion shifts the log-odds of both groups by the same amount ",
    "and the odds ratio stays fixed at 8. Afterwards (shaded area), the 10th decile slows down near the ceiling, the 1st keeps the same pace ",
    "and the odds ratio falls. Source: author's elaboration."
  ) else paste0(
    "Valores hipotéticos, sem dados observados. Até o período 20, a expansão desloca o log-odds dos dois grupos pelo mesmo valor ",
    "e a razão de chance fica fixa em 8. Depois (área sombreada), o 10º decil desacelera perto do teto, o 1º segue no mesmo ritmo ",
    "e a razão de chance cai. Fonte: elaboração do autor."
  ),
  script_path = here::here("posts", "simulacao-saturacao", "plot.R"),
  largura = LARGURA_TEXTO, altura = ALTURA_PADRAO, idioma = IDIOMA
)

print(round(sim[c(1, 11, 21, 26, 31, 36), ], 3))
