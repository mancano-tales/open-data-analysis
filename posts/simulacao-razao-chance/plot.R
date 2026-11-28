# ==============================================================================
# 01_simulacao_razao_chance.R
# Simulacao didatica: com razao de chance constante entre o decil mais rico e o
# mais pobre, as duas taxas crescem desde o inicio; o decil mais rico ganha mais
# vagas enquanto esta longe do teto, e o mais pobre passa a ganhar mais perto dele.
# Ilustra o argumento do capitulo 0201, secao sec-p2v2-mmi (paragrafo M2).
# Nao usa dados: todos os valores sao simulados.
# OPEN DATA ANALYSIS: copia do script da dissertacao com uma chave de idioma.
# FIG_IDIOMA=pt (padrao) desenha a figura da dissertacao, e FIG_IDIOMA=en a
# traduz. So o texto muda. Saida em output/figures/<fig-label>[-pt]/.
# Saida: rascunho em output/graphs/ e versao final em
#   6-images-tables/final/simulacao-razao-chance/ (finalizar_figura).
# Revisao cruzada do Codex (2026-10-21): o painel de indice (inicio = 100) foi
# retirado por sugerir que os pobres ganham mais vagas; entrou o painel de
# vagas novas acumuladas por 100 jovens.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "plot_theme.R"))
library(patchwork)
theme_set(thesis_theme())
IDIOMA <- Sys.getenv("FIG_IDIOMA", "pt")
stopifnot(IDIOMA %in% c("pt", "en"))
TR <- function(pt, en) if (IDIOMA == "pt") pt else en
SUFIXO <- if (IDIOMA == "pt") "-pt" else ""

# Parametros da simulacao -------------------------------------------------------
razao_chance <- 8 # razao de chance fixa entre o 10o e o 1o decil
taxa_ricos_ini <- 0.20 # taxa inicial do decil mais rico
taxa_ricos_fim <- 0.80 # taxa final do decil mais rico
n_periodos <- 20
tamanho_grupo <- 100 # jovens em cada decil (grupos de mesmo tamanho)

logit <- function(p) log(p / (1 - p))
inv_logit <- function(x) 1 / (1 + exp(-x))

# A expansao desloca o log-odds de todos pelo mesmo valor a cada periodo
lo_ricos <- seq(logit(taxa_ricos_ini), logit(taxa_ricos_fim), length.out = n_periodos + 1)
lo_pobres <- lo_ricos - log(razao_chance)

sim <- data.frame(
  periodo = 0:n_periodos,
  ricos = inv_logit(lo_ricos),
  pobres = inv_logit(lo_pobres)
)
sim$razao <- (sim$ricos / (1 - sim$ricos)) / (sim$pobres / (1 - sim$pobres))
stopifnot(all(abs(sim$razao - razao_chance) < 1e-9))
sim$vagas_ricos <- tamanho_grupo * (sim$ricos - sim$ricos[1])
sim$vagas_pobres <- tamanho_grupo * (sim$pobres - sim$pobres[1])

longo <- function(df, cols, rotulos) {
  out <- do.call(rbind, lapply(seq_along(cols), function(i) {
    data.frame(periodo = df$periodo, valor = df[[cols[i]]], grupo = rotulos[i])
  }))
  out$grupo <- factor(out$grupo, levels = rotulos)
  out
}
rotulos <- TR(c("10º decil (mais rico)", "1º decil (mais pobre)"),
              c("10th decile (richest)", "1st decile (poorest)"))
cores <- setNames(PALETA_QUALITATIVA[c(4, 5)], rotulos)

# Eixo X identico nos dois paineis (patchwork empilhado)
escala_x <- scale_x_continuous(
  breaks = seq(0, n_periodos, 5), limits = c(0, n_periodos),
  expand = expansion(mult = c(0.02, 0.02))
)

rotulo_fim <- function(df, vjust_pobres = -0.7) {
  d <- df[df$periodo == n_periodos, ]
  d$vj <- ifelse(d$grupo == rotulos[2], vjust_pobres, -0.7)
  geom_text(
    data = d, aes(x = periodo, y = valor, label = grupo, colour = grupo, vjust = vj),
    hjust = 1, size = 2.9, family = THESIS_FONT, show.legend = FALSE
  )
}

# Painel A: taxas de acesso e razao de chance (eixo da direita) -----------------
fator_rc <- 5 # razao de chance 0-20 no eixo da direita = 0-100 no da esquerda
d_a <- longo(sim, c("ricos", "pobres"), rotulos)
d_a$valor <- 100 * d_a$valor
p_a <- ggplot(d_a, aes(periodo, valor, colour = grupo)) +
  geom_line(
    data = sim, aes(periodo, razao * fator_rc), inherit.aes = FALSE,
    linewidth = 0.6, linetype = "dashed", colour = PALETA_QUALITATIVA[8]
  ) +
  annotate("text",
    x = 0.3, y = razao_chance * fator_rc, label = TR("Razão de chance (eixo da direita)", "Odds ratio (right axis)"),
    hjust = 0, vjust = -0.6, size = 2.9, family = THESIS_FONT, colour = PALETA_QUALITATIVA[8]
  ) +
  geom_line(linewidth = 0.8) +
  rotulo_fim(d_a[d_a$grupo == rotulos[1], ]) +
  # rotulo do 1o decil no inicio da linha, onde nao cruza a razao de chance
  geom_text(
    data = d_a[d_a$grupo == rotulos[2] & d_a$periodo == 0, ],
    aes(x = periodo, y = valor, label = grupo, colour = grupo),
    hjust = 0, vjust = -0.8, size = 2.9, family = THESIS_FONT, show.legend = FALSE
  ) +
  escala_x +
  scale_y_continuous(
    limits = c(0, 100), breaks = seq(0, 100, 25),
    sec.axis = sec_axis(~ . / fator_rc, name = TR("Razão de chance", "Odds ratio"), breaks = seq(0, 20, 4))
  ) +
  scale_colour_manual(values = cores, guide = "none") +
  labs(x = NULL, y = TR("Taxa de acesso (%)", "Access rate (%)"),
       subtitle = TR("A. Taxas de acesso e razão de chance", "A. Access rates and odds ratio"))

# Painel B: vagas novas acumuladas por 100 jovens -------------------------------
d_b <- longo(sim, c("vagas_ricos", "vagas_pobres"), rotulos)
p_b <- ggplot(d_b, aes(periodo, valor, colour = grupo)) +
  geom_line(linewidth = 0.8) +
  rotulo_fim(d_b) +
  escala_x +
  scale_y_continuous(
    limits = c(0, 70), breaks = seq(0, 60, 20),
    sec.axis = dup_axis(name = NULL, labels = NULL)
  ) +
  scale_colour_manual(values = cores, guide = "none") +
  labs(
    x = TR("Período da expansão (simulado)", "Expansion period (simulated)"), y = TR("Vagas novas por 100 jovens", "New places per 100 young people"),
    subtitle = TR("B. Vagas novas acumuladas desde o início", "B. New places accumulated since the start")
  )

fig <- (p_a / p_b) + plot_layout(heights = c(1.3, 1))

# ── LEGENDA / DRAFT PARA O QUARTO ────────────────────────────────────────────
# fig-cap: "Simulação didática: taxas de acesso e vagas novas de dois decis de renda com razão de chance constante."
# fig-label: fig-simulacao-razao-chance
# Nota metodológica (bloco fignote no .qmd):
#   "Valores hipotéticos. Razão de chance fixa em 8 entre o 10º e o 1º decil;
#    a expansão desloca o log-odds dos dois grupos pelo mesmo valor a cada
#    período, levando o 10º decil de 20% a 80%. Grupos de 100 jovens cada."
# Variáveis-chave: nenhuma (simulação)
# Referência cruzada no texto: @fig-simulacao-razao-chance (apêndice, citada no ¶M2 do 0201)
# Dimensões: LARGURA_TEXTO × ALTURA_ALTA  (6.27 × 5.00 in, 300 dpi)
# Paleta: PALETA_QUALITATIVA (4 = 10º decil, 5 = 1º decil, 8 = razão de chance)
# ─────────────────────────────────────────────────────────────────────────────
salvar_grafico(fig, paste0("Simulacao_Razao_Chance_Constante_", IDIOMA),
  largura = LARGURA_TEXTO, altura = ALTURA_ALTA, formato = "png"
)

# ── LEGENDA / DRAFT PARA O QUARTO ────────────────────────────────────────────
# (mesmo bloco acima; versão promovida para 6-images-tables/final/)
# fig-label: fig-simulacao-razao-chance
# Dimensões: LARGURA_TEXTO × ALTURA_ALTA  (6.27 × 5.00 in, 300 dpi)
# Paleta: PALETA_QUALITATIVA
# ─────────────────────────────────────────────────────────────────────────────
finalizar_figura(
  plot = fig,
  fig_label = paste0("simulacao-razao-chance", SUFIXO),
  fig_cap = TR("Simulação didática: taxas de acesso e vagas novas de dois decis de renda com razão de chance constante.",
               "Didactic simulation: access rates and new places of two income deciles with a constant odds ratio."),
  nota = if (IDIOMA == "en") paste0(
    "Hypothetical values, no observed data. The odds ratio between the 10th and the 1st decile is fixed at 8, ",
    "and the expansion shifts the log-odds of both groups by the same amount in each period, taking the 10th decile from 20\\% to 80\\% ",
    "and the 1st from 3\\% to 33\\%. Panel B: accumulated new places, assuming groups of 100 young people each. ",
    "Source: author's elaboration."
  ) else paste0(
    "Valores hipotéticos, sem dados observados. A razão de chance entre o 10º e o 1º decil fica fixa em 8, ",
    "e a expansão desloca o log-odds dos dois grupos pelo mesmo valor a cada período, levando o 10º decil de 20\\% a 80\\% ",
    "e o 1º de 3\\% a 33\\%. Painel B: vagas novas acumuladas supondo grupos de 100 jovens cada. ",
    "Fonte: elaboração do autor."
  ),
  script_path = here::here("posts", "simulacao-razao-chance", "plot.R"),
  largura = LARGURA_TEXTO, altura = ALTURA_ALTA, idioma = IDIOMA
)

# Numeros para o texto ----------------------------------------------------------
print(round(sim[c(1, 6, 11, 16, 21), c("periodo", "ricos", "pobres", "vagas_ricos", "vagas_pobres")], 3))
