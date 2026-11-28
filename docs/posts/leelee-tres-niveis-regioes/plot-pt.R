# ==============================================================================
# posts/leelee-tres-niveis-regioes/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# leelee-tres-niveis-regioes-pt/2026-10-26_1232_gerar_figuras_residuais_pt.R.
# Saida: output/figures/leelee-tres-niveis-regioes-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "leelee-tres-niveis-regioes", "plot.R"),
  figuras = list(
    `leelee-tres-niveis-regioes` = list(
      caption = "Taxas de matrícula primária, secundária e na educação terciária, Brasil, regiões do mundo e países individuais, 1950–2010.",
      nota = "Linhas coloridas: Brasil e médias regionais ponderadas pela população, como na figura do texto. Linhas cinzas: cada um dos outros 110 países da base de dados. Fonte: Lee e Lee (2016)."
    )
  ),
  script_path = here::here("posts", "leelee-tres-niveis-regioes", "plot-pt.R")
)
