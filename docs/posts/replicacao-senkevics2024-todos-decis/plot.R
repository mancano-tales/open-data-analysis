# ==============================================================================
# 120_Fig_Coortes_Todos_Decis.R
# ==============================================================================
# A figura do 080 (layout dos autores, coorte na cor) estendida aos DEZ decis de
# renda, e nao so ao 1o e ao 10o. Nenhuma consulta nova: a matriz do 030 sempre
# teve os dez decis; o recorte 1D/10D era so na hora de plotar.
#
# DUAS VARIANTES, porque dez decis nao cabem num arranjo so.
#
#   A (pagina inteira) — facet_grid(decil de renda ~ destino): 30 paineis, com
#     as bolhas e a coorte na cor, exatamente como o 080. Preserva a orientacao
#     dos autores (destino nas colunas) e permite ler cada decil isoladamente.
#     Custo: figura de pagina cheia, bolhas pequenas.
#
#   B (compacta) — facet_grid(destino ~ coorte), com o decil de renda em paleta
#     SEQUENCIAL: 12 paineis, dez curvas em cada. Mostra o GRADIENTE de renda
#     inteiro e como ele se abre ou fecha entre coortes. Custo: comparar coortes
#     passa a exigir varredura entre paineis (rank 2) em vez de leitura dentro
#     do painel (rank 1), e curvas vizinhas ficam dificeis de separar
#     individualmente — le-se o leque, nao a linha.
#
# A B e a que responde melhor "o que acontece no meio da distribuicao", que e
# justamente o que o recorte 1D/10D escondia.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(purrr)
  library(ggplot2)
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
RAIZ <- here::here("posts", "replicacao-senkevics2024-todos-decis", "data")
DIR_FIG <- here::here("output", "graphs", "replicacao-senkevics2024")
COORTES <- c(2012, 2014, 2017, 2019)
NIVEIS_D <- paste0(1:10, "D")

matriz <- map_dfr(COORTES, function(ano) {
  f <- file.path(RAIZ, sprintf("coorte_%d_030_matriz_final.csv", ano))
  if (!file.exists(f)) stop("Falta a matriz da coorte ", ano)
  read_csv(f, col_types = cols(
    income_D = col_character(), performance = col_character(),
    choice = col_character(), n = col_double()
  )) %>% mutate(coorte = ano)
})

dados <- matriz %>%
  group_by(coorte, income_D, performance) %>%
  mutate(n_cel = sum(n)) %>%
  ungroup() %>%
  group_by(coorte, income_D) %>%
  mutate(I = n_cel / sum(n_cel) * 3) %>% # *3: n_cel repete nos tres destinos
  ungroup() %>%
  mutate(
    P = n / n_cel,
    q = match(performance, NIVEIS_D),
    destino = factor(
      recode(choice,
        "No Access" = tr("Sem acesso", "No access"), "Public" = tr("Setor público", "Public sector"), "Private" = tr("Setor privado", "Private sector")
      ),
      levels = c(tr("Sem acesso", "No access"), tr("Setor público", "Public sector"), tr("Setor privado", "Private sector"))
    ),
    decil_renda = factor(income_D, levels = NIVEIS_D, labels = if (IDIOMA == "pt") paste0(1:10, "º") else c("1st", "2nd", "3rd", paste0(4:10, "th"))),
    coorte_f = factor(coorte, levels = COORTES)
  )

# I soma 1 por coorte x decil de renda.
stopifnot(all(abs(
  dados %>%
    filter(choice == "No Access") %>%
    group_by(coorte_f, decil_renda) %>%
    summarise(s = sum(I), .groups = "drop") %>% pull(s)
) - 1 < 1e-8))

CORES_COORTE <- .paleta_sequencial_hcl(6)[c(5, 4, 3, 1)]

# ------------------------------------------------------------------------------
# Variante A — pagina inteira, 10 x 3, no layout do 080
# ------------------------------------------------------------------------------
fa <- ggplot(dados, aes(x = q, y = P, colour = coorte_f, group = coorte_f)) +
  geom_line(linewidth = 0.28, alpha = 0.6) +
  geom_point(aes(size = I), alpha = 0.55) +
  facet_grid(decil_renda ~ destino) +
  scale_size_area(max_size = 3.2, guide = "none") +
  scale_colour_manual(values = CORES_COORTE, name = tr("Coorte", "Cohort")) +
  scale_x_continuous(breaks = c(1, 5, 10), minor_breaks = NULL) +
  scale_y_continuous(
    labels = PCT,
    breaks = c(0, 0.4, 0.8), minor_breaks = NULL
  ) +
  coord_cartesian(ylim = c(0, 0.9)) +
  labs(
    x = tr("Decil de desempenho no ENEM", "ENEM performance decile"),
    y = tr("Probabilidade prevista  ·  linhas = decil de renda", "Predicted probability  ·  rows = income decile"),
    caption = tr("Tamanho do ponto: peso da célula na distribuição do decil de renda.", "Point size: weight of the cell in the income decile distribution.")
  ) +
  guides(colour = guide_legend(override.aes = list(size = 2.2))) +
  theme(
    legend.position = "top",
    plot.caption = element_text(hjust = 0),
    panel.spacing.y = unit(1.5, "pt")
  )

salvar_grafico(fa,
  prefixo = paste0("120_Fig_TodosDecis_PaginaInteira_", IDIOMA),
  largura = LARGURA_TEXTO, altura = 9.2, dir = DIR_FIG, formato = "png"
)
salvar_grafico(fa,
  prefixo = paste0("120_Fig_TodosDecis_PaginaInteira_", IDIOMA),
  largura = LARGURA_TEXTO, altura = 9.2, dir = DIR_FIG, formato = "pdf"
)

# ------------------------------------------------------------------------------
# Variante B — compacta, o gradiente de renda inteiro
# ------------------------------------------------------------------------------
fb <- ggplot(dados, aes(x = q, y = P, colour = decil_renda, group = decil_renda)) +
  geom_line(linewidth = 0.42) +
  facet_grid(destino ~ coorte_f) +
  scale_colour_manual(
    # .paleta_sequencial_hcl vai de ESCURO para claro, entao sem o rev() o 1o
    # decil sairia escuro e o 10o claro — o oposto da convencao de magnitude
    # (maior = mais escuro) e o oposto do que a legenda afirma. Geramos 12 e
    # descartamos as duas pontas mais claras para o 1o decil nao ficar invisivel.
    values = rev(.paleta_sequencial_hcl(12)[1:10]), name = tr("Decil de renda", "Income decile"),
    guide = guide_legend(nrow = 1, label.position = "bottom", keywidth = unit(11, "pt"))
  ) +
  scale_x_continuous(breaks = c(1, 5, 10), minor_breaks = NULL) +
  scale_y_continuous(labels = PCT, minor_breaks = NULL) +
  coord_cartesian(ylim = c(0, 0.9)) +
  labs(
    x = tr("Decil de desempenho no ENEM", "ENEM performance decile"),
    y = tr("Probabilidade prevista", "Predicted probability"),
    caption = tr(
      paste0(
        "Claro = mais pobre, escuro = mais rico. Leia o leque, não a linha isolada: ",
        "a distância entre a\nprimeira e a última curva é o hiato de renda, ",
        "e o quanto ele se fecha entre coortes é a mudança."
      ),
      paste0(
        "Light = poorest, dark = richest. Read the fan, not a single line: ",
        "the distance between the\nfirst and last curves is the income gap, ",
        "and how much it closes across cohorts is the change."
      )
    )
  ) +
  theme(legend.position = "top", plot.caption = element_text(hjust = 0, lineheight = 1.15))

# PROMOVER=TRUE grava so a variante compacta em final/ (2026-10-20, escolhida
# pelo autor para o apendice). A legenda de leitura sai de dentro da imagem e
# vai para a nota, como nas demais figuras promovidas.
if (!as.logical(Sys.getenv("PROMOVER", "TRUE"))) {
  salvar_grafico(fb,
    prefixo = paste0("120_Fig_TodosDecis_Compacta_", IDIOMA),
    largura = LARGURA_TEXTO, altura = 5.2, dir = DIR_FIG, formato = "png"
  )
  salvar_grafico(fb,
    prefixo = paste0("120_Fig_TodosDecis_Compacta_", IDIOMA),
    largura = LARGURA_TEXTO, altura = 5.2, dir = DIR_FIG, formato = "pdf"
  )
} else {
  finalizar_figura(
    plot = fb + labs(caption = NULL),
    fig_label = paste0("replicacao-senkevics2024-todos-decis", if (IDIOMA == "pt") "-pt" else ""),
    fig_cap = tr(
      paste(
        "Probabilidade prevista de não acesso e de ingresso nos setores público e",
        "privado por decil de desempenho no ENEM, para os dez decis de renda,",
        "Brasil, coortes de concluintes do ensino médio de 2012, 2014, 2017 e 2019."
      ),
      paste(
        "Predicted probability of no access, public-sector and private-sector entry",
        "by ENEM performance decile, for all ten income deciles, Brazil,",
        "secondary-school cohorts of 2012, 2014, 2017 and 2019."
      )
    ),
    nota = tr(
      paste(
        "Cada linha é um decil de renda familiar per capita, do mais pobre (claro)",
        "ao mais rico (escuro); as colunas são as coortes e as linhas de painéis,",
        "os destinos em até cinco anos. A distância entre a primeira e a última",
        "curva é a diferença por renda. Mesmo desenho, vínculo e divergências da",
        "figura das coortes de 2012 e 2019. Detalhes no"
      ),
      paste(
        "Each line is a per-capita family income decile, from poorest (light) to",
        "richest (dark); columns are cohorts and panel rows are destinations",
        "within five years. The distance between the first and last curves is the",
        "income gap. Same design, linkage and departures as the 2012 and 2019",
        "cohort figure. Details in"
      )
    ),
    fonte = tr(
      "INEP --- Censo Escolar, ENEM e Censo da Educação Superior, vinculados por CPF mascarado via SEDAP+",
      "INEP --- Censo Escolar, ENEM and Censo da Educação Superior, linked by masked CPF via SEDAP+"
    ),
    apendice = "sec-fignote-replicacao-senkevics2024-quatro-coortes",
    script_path = here::here("posts", "replicacao-senkevics2024-todos-decis", "plot.R"),
    largura = LARGURA_TEXTO, altura = 5.2
  )
}

# ------------------------------------------------------------------------------
# O que o recorte 1D/10D escondia: o hiato decil a decil contra o 1o
# ------------------------------------------------------------------------------
grad <- dados %>%
  filter(choice == "No Access") %>%
  group_by(coorte_f, decil_renda) %>%
  summarise(P_medio = sum(P * I), .groups = "drop")

cat("\n=== Probabilidade media de NAO-acesso, por decil de renda e coorte ===\n")
print(as.data.frame(
  grad %>%
    mutate(P_medio = round(100 * P_medio, 1)) %>%
    tidyr::pivot_wider(names_from = coorte_f, values_from = P_medio, names_prefix = "ano_")
), row.names = FALSE)

cat("\n[OK] 120 concluido.\n")
