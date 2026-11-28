# ==============================================================================
# posts/leelee-secundario-terciario/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# leelee-secundario-terciario-pt/2026-10-26_1232_gerar_figuras_residuais_pt.R.
# Saida: output/figures/leelee-secundario-terciario-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "leelee-secundario-terciario", "plot.R"),
  figuras = list(
    `leelee-secundario-terciario` = list(
      caption = "Taxas de matrícula no ensino secundário e na educação terciária, Brasil e regiões do mundo, 1950–2010.",
      nota = "Secundário: taxa bruta de matrícula ajustada pela repetência; terciário: taxa bruta de matrícula. Intervalos quinquenais, para o Brasil e para a média de cada região da base, ponderada pela população de 15 a 64 anos; a média latino-americana exclui o Brasil. A série brasileira do secundário provavelmente cobre só o ensino médio até os anos 1990. Os países de cada região, as médias não ponderadas e o nível primário estão no \\hyperref[sec-fignote-leelee-secundario-terciario]{Apêndice~\\ref*{sec-fignote-leelee-secundario-terciario}}. Fonte: Lee e Lee (2016)."
    )
  ),
  script_path = here::here("posts", "leelee-secundario-terciario", "plot-pt.R")
)
