# 310_Cap3_LeeLee_Niveis_Comparacao
# ==============================================================================
# Capítulo 3 (0302-pt), marcador "gráficos de Lee e Lee": taxas de matrícula
# no secundário e no terciário, Brasil contra médias regionais, 1950–2010.
#
# Argumento: o secundário é condição necessária do terciário. O terciário
# brasileiro ficou parado entre 1975 e 1995 (~11%) com um secundário muito
# estreito (14–18% entre 1970 e 1990), abaixo de todas as médias regionais
# comparáveis.
#
# DECISÕES DO AUTOR (2026-10-12, segunda rodada):
#   - Só o Brasil contra MÉDIAS regionais; nada de países individuais no texto
#     (as séries por país de Lee & Lee oscilam demais e geram dúvida).
#   - Sem linhas cinza de fundo no texto (poluíam).
#   - Texto: só secundário e terciário. Apêndice: os três níveis, os países ao
#     fundo e todas as regiões.
#   - Terceira rodada: todas as regiões do mundo no texto, com a legenda no
#     menor número de linhas possível (rótulos curtos, 4 colunas → 2 linhas).
#   - Quarta rodada (2026-10-13): sem média mundial (exigiria ponderação
#     populacional); a composição de cada região vai para o apêndice, e a
#     fignote remete a ele.
#
# RASCUNHOS (Fase 1, output/graphs/, gitignored):
#   TX — texto: Brasil + as seis regiões de Lee & Lee.
#   AP — apêndice: três níveis, mesmas séries, países em cinza ao fundo.
#
# DECISÕES TÉCNICAS:
#   - Médias NÃO ponderadas por população: ponderar faria a América Latina
#     ser quase Brasil + México, e a comparação viraria Brasil contra ele mesmo.
#   - América Latina exclui o Brasil.
#   - Regiões e nomes = variável region_code do LeeLee_v1.dta, com os rótulos
#     de valor dos próprios autores (Advanced Economies, Asia and the Pacific,
#     Eastern Europe, Latin America and the Caribbean, Middle East and North
#     Africa, Sub-Saharan Africa). 111 países. A lista país → região é gravada
#     em 310_LeeLee_regioes.csv para o apêndice.
#   - Definição conferida no artigo (2026-10-13): pri e sec são taxas brutas
#     ajustadas pela repetência ("adjusted enrollment ratios", pp. 148–149);
#     ter é a taxa bruta SEM ajuste ("we use unadjusted gross enrollment
#     ratios for tertiary education", p. 149). De 1950 a 2010 os dados vêm de
#     Barro e Lee (2013), p. 151. Para o secundário, os autores seguem a
#     classificação da UNESCO, que põe no secundário as séries finais do antigo
#     primário (p. 149); a série brasileira dos anos 1980 parece cobrir só o
#     2º grau (Kang 2023, p. 6: taxa líquida do ensino médio de 13,7% em 1983),
#     o que explicaria o salto de 1990–2000 e exagera a distância do Brasil.
#   - Lee & Lee é painel balanceado (retroprojeção): a composição de cada
#     média não muda ao longo do tempo (conferido abaixo, stopifnot).
#   - Escala Y fixa entre painéis (WRITING-STYLE 13.6, regra 5).
#
# ⚠️ QUEBRA DE CLASSIFICAÇÃO NO SECUNDÁRIO BRASILEIRO (a conferir):
#   o salto de 16% (1990) para 85% (2000) é grande demais para ser só
#   expansão. Hipótese: até a ISCED 1997 as séries 5–8 do 1º grau entravam
#   como primário; depois passaram a secundário inferior. Conferir na
#   documentação de Lee & Lee (2016) antes de citar.
#
# FONTE: Lee, J.-W. & Lee, H. (2016). Human capital in the long run. Journal
#   of Development Economics 122: 147–169. LeeLee_v1 (cópia local em
#   4-DA-Code/2025-10_Lee-Lee_Paglayan/LeeLee.csv; o objeto lee_lee_2016 do
#   educabr2 traz só a escolaridade concluída, não as taxas de matrícula).
# ==============================================================================

library(dplyr)
library(tidyr)
library(ggplot2)

source(here::here("shared-pipeline", "utils", "plot_theme.R"))
theme_set(thesis_theme())

ANO_INICIO <- 1950
ANO_FIM <- 2010

# ODA: a base LeeLee_v1 de Lee e Lee (2016) nao e redistribuida aqui. Salve a
# versao em CSV (separador ";") distribuida pelos autores em data-raw/lee-lee/.
CAMINHO_LL <- here::here("data-raw", "lee-lee", "LeeLee.csv")
if (!file.exists(CAMINHO_LL)) {
  stop("Base de Lee e Lee (2016) ausente em data-raw/lee-lee/LeeLee.csv.", call. = FALSE)
}
ll <- read.csv2(CAMINHO_LL) |>
  as_tibble() |>
  filter(sex == "MF", year >= ANO_INICIO, year <= ANO_FIM) |>
  select(region_code, country, year, pop, pri, sec, ter) |>
  pivot_longer(c(pri, sec, ter), names_to = "nivel", values_to = "taxa") |>
  mutate(nivel = factor(nivel,
    levels = c("pri", "sec", "ter"),
    labels = c("Primary", "Secondary", "Tertiary")
  ))

stopifnot(!anyNA(ll$taxa), !anyNA(ll$pop)) # painel balanceado

# Rótulos curtos dos nomes que os autores dão em region_code, para a legenda
# caber em duas linhas; a fignote diz que a América Latina exclui o Brasil.
REGIOES <- c(
  "1" = "Advanced economies",
  "2" = "Asia & Pacific",
  "3" = "Eastern Europe",
  "4" = "Latin America",
  "5" = "Middle East & N. Africa",
  "6" = "Sub-Saharan Africa"
)

# Nomes completos, como nos rótulos de valor de region_code no .dta
REGIOES_AUTORES <- c(
  "1" = "Advanced Economies",
  "2" = "Asia and the Pacific",
  "3" = "Eastern Europe",
  "4" = "Latin America and the Caribbean",
  "5" = "Middle East and North Africa",
  "6" = "Sub-Saharan Africa"
)

# ponderar = TRUE: média ponderada pela população de 15 a 64 anos (pop, em
# milhares, do próprio LeeLee_v1). É uma aproximação: o banco não traz a
# população em idade escolar de cada nível. Pedido do autor em 2026-10-13,
# para comparar com a média simples.
media <- function(df, rotulo, ponderar = FALSE) {
  df |>
    group_by(year, nivel) |>
    summarise(
      taxa = if (ponderar) weighted.mean(taxa, pop) else mean(taxa),
      n = n(), .groups = "drop"
    ) |>
    mutate(serie = rotulo)
}

brasil <- ll |> filter(country == "Brazil") |> mutate(serie = "Brazil")
medias_regionais <- function(ponderar) {
  ll |>
    filter(country != "Brazil") |>
    group_by(region_code) |>
    group_modify(~ media(.x, REGIOES[as.character(.y$region_code)], ponderar)) |>
    ungroup()
}
regioes <- medias_regionais(FALSE)
regioes_pond <- medias_regionais(TRUE)

# ── Paleta ───────────────────────────────────────────────────────────────────
# Brasil em preto e mais grosso; seis regiões nas cores Okabe-Ito.
cores <- c(
  "Brazil" = COR_NACIONAL,
  "Latin America" = PALETA_QUALITATIVA[1],
  "Advanced economies" = PALETA_QUALITATIVA[4],
  "Eastern Europe" = PALETA_QUALITATIVA[2],
  "Asia & Pacific" = PALETA_QUALITATIVA[3],
  "Middle East & N. Africa" = PALETA_QUALITATIVA[6],
  "Sub-Saharan Africa" = PALETA_QUALITATIVA[5]
)

montar <- function(dados, cores, niveis, fundo = NULL, ncol_leg = 4) {
  dados <- dados |>
    filter(nivel %in% niveis, serie %in% names(cores)) |>
    mutate(serie = factor(serie, levels = names(cores)))
  larg <- setNames(c(1.1, rep(0.65, length(cores) - 1)), names(cores))
  p <- ggplot(dados, aes(year, taxa))
  if (!is.null(fundo)) {
    p <- p + geom_line(
      data = fundo |> filter(nivel %in% niveis),
      aes(group = country), colour = "grey88", linewidth = 0.2
    )
  }
  p +
    geom_line(aes(colour = serie, linewidth = serie)) +
    scale_colour_manual(values = cores, name = NULL) +
    scale_linewidth_manual(values = larg, name = NULL) +
    facet_wrap(~nivel, nrow = 1) +
    scale_x_continuous(
      breaks = seq(ANO_INICIO, ANO_FIM, 20),
      expand = expansion(mult = 0.03)
    ) +
    scale_y_continuous(
      limits = c(0, 100), breaks = seq(0, 100, 25),
      labels = function(x) paste0(x, "%")
    ) +
    labs(x = NULL, y = "Enrollment ratio") +
    theme(
      legend.position = "bottom", panel.spacing.x = unit(0.6, "cm"),
      legend.key.width = unit(0.5, "cm"), legend.spacing.x = unit(0.1, "cm"),
      legend.margin = margin(0, 0, 0, 0)
    ) +
    guides(colour = guide_legend(ncol = ncol_leg, byrow = TRUE))
}

todas <- bind_rows(brasil, regioes)
todas_pond <- bind_rows(brasil, regioes_pond)
dois_niveis <- c("Secondary", "Tertiary")

p_tx <- montar(todas, cores, dois_niveis)
p_ap <- montar(todas, cores, levels(ll$nivel),
  fundo = ll |> filter(country != "Brazil")
)

# ── LEGENDA / DRAFT PARA O QUARTO ────────────────────────────────────────────
# fig-cap: "Secondary and tertiary enrollment ratios, Brazil and regional
#           averages, 1950–2010. Source: Lee and Lee (2016)."
# fig-label: fig-leelee-secundario-terciario
# Nota metodológica: taxa de matrícula ajustada (Lee & Lee), intervalos de
#   5 anos; médias regionais simples (não ponderadas), América Latina sem o
#   Brasil; composição das regiões no apêndice.
# Variáveis-chave: sec, ter (LeeLee_v1, sex == "MF")
# Referência cruzada no texto: @fig-leelee-secundario-terciario
# Dimensões: LARGURA_TEXTO × ALTURA_PADRAO (texto); ALTURA_ALTA (apêndice)
# Paleta: PALETA_QUALITATIVA + COR_NACIONAL (Brasil)
# ─────────────────────────────────────────────────────────────────────────────
salvar_grafico(p_tx, "310_Cap3_LeeLee_TX_texto_todas_regioes")
salvar_grafico(p_ap, "310_Cap3_LeeLee_AP_apendice_tres_niveis", altura = ALTURA_ALTA)
salvar_grafico(montar(todas_pond, cores, dois_niveis), "310_Cap3_LeeLee_TX_ponderada")

# ── PROMOÇÃO (2026-10-13) ────────────────────────────────────────────────────
# O autor escolheu a versão PONDERADA pela população de 15 a 64 anos (foi ele
# quem levantou que uma média sem ponderação não representa a região). A média
# simples fica como conferência no apêndice: as conclusões do texto valem nas
# duas (Brasil abaixo de todas as médias regionais no secundário em 1980–1990).
p_tx_final <- montar(todas_pond, cores, dois_niveis)
p_ap_final <- montar(todas_pond, cores, levels(ll$nivel),
  fundo = ll |> filter(country != "Brazil")
)
SCRIPT <- here::here("posts", "leelee-secundario-terciario", "plot.R")
FONTE_LL <- "Lee and Lee (2016)"

finalizar_figura(
  plot = p_tx_final,
  fig_label = "leelee-secundario-terciario",
  fig_cap = "Secondary and tertiary enrollment ratios, Brazil and world regions, 1950–2010.",
  nota = paste(
    "Secondary: gross enrollment ratio adjusted for grade repetition;",
    "tertiary: gross enrollment ratio. Five-year intervals, for Brazil and for",
    "the average of each region in the dataset, weighted by the population aged",
    "15--64; the Latin American average excludes Brazil. The Brazilian secondary",
    "series probably covers only upper secondary education until the 1990s. The",
    "countries in each region, the unweighted averages and the primary level are in"
  ),
  apendice = "sec-fignote-leelee-secundario-terciario",
  fonte = FONTE_LL,
  script_path = SCRIPT
)
finalizar_figura(
  plot = p_ap_final,
  fig_label = "leelee-tres-niveis-regioes",
  fig_cap = "Primary, secondary and tertiary enrollment ratios, Brazil, world regions and individual countries, 1950–2010.",
  nota = paste(
    "Coloured lines: Brazil and population-weighted regional averages, as in",
    "the figure in the text. Grey lines: each of the other 110 countries in",
    "the dataset."
  ),
  fonte = FONTE_LL,
  script_path = SCRIPT,
  altura = ALTURA_ALTA
)

# Simples vs. ponderada, anos-chave
print(
  bind_rows(
    regioes |> mutate(tipo = "simples"),
    regioes_pond |> mutate(tipo = "ponderada")
  ) |>
    filter(nivel != "Primary", year %in% c(1970, 1980, 1990, 2000, 2010)) |>
    mutate(taxa = round(taxa, 1)) |>
    select(nivel, serie, tipo, year, taxa) |>
    pivot_wider(names_from = year, values_from = taxa) |>
    arrange(nivel, serie, tipo),
  n = 30, width = 200
)

# Composição das regiões (para o apêndice): país → região, como no .dta
ll |>
  distinct(region_code, country) |>
  mutate(regiao = REGIOES_AUTORES[as.character(region_code)]) |>
  arrange(region_code, country) |>
  select(region_code, regiao, country) |>
  write.csv(here::here("output", "310_LeeLee_regioes.csv"), row.names = FALSE)

print(
  todas |>
    filter(nivel != "Primary", year %in% c(1950, 1970, 1980, 1990, 2000, 2010)) |>
    mutate(taxa = round(taxa, 1)) |>
    select(nivel, serie, year, taxa) |>
    pivot_wider(names_from = year, values_from = taxa) |>
    arrange(nivel, serie),
  n = 30
)
