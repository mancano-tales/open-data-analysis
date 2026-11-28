# ==============================================================================
# posts/educabr2-source-coverage/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# educabr2-source-coverage-pt/2026-10-26_1534_gerar_figuras_residuais_pt.R.
# Saida: output/figures/educabr2-source-coverage-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "educabr2-source-coverage", "plot.R"),
  figuras = list(
    `educabr2-source-coverage` = list(
      caption = "Cobertura temporal das nove fontes harmonizadas pelo educabr2, 1870–2024.",
      nota = "Cada barra abrange os anos cobertos por uma fonte incluída no pacote. Nenhuma fonte isolada cobre o século inteiro: os cadastros oficiais começam apenas em 1995, a compilação histórica do IBGE termina em 1980, e a lacuna entre ambos é preenchida por reconstruções acadêmicas. Fonte: pacote educabr2 para R, inst/dict/vocabularies/sources.yaml."
    )
  ),
  script_path = here::here("posts", "educabr2-source-coverage", "plot-pt.R")
)
