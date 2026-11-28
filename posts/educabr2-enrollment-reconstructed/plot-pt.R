# ==============================================================================
# posts/educabr2-enrollment-reconstructed/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# educabr2-enrollment-reconstructed-pt/2026-10-26_1711_gerar_figuras_residuais_pt.R.
# Saida: output/figures/educabr2-enrollment-reconstructed-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "educabr2-enrollment-reconstructed", "plot.R"),
  figuras = list(
    `educabr2-enrollment-reconstructed` = list(
      caption = "A subcontagem da educação a distância e os totais reconstruídos da educação terciária, 2000–2008.",
      nota = "A linha contínua representa o total publicado pelo INEP (apenas presencial). A linha tracejada soma a matrícula em EAD acompanhada separadamente (os totais reconstruídos do pacote, is\\_derived = TRUE). A faixa sombreada é a subcontagem resultante, que alcança cerca de 728 mil estudantes em 2008, às vésperas da reforma cadastral de 2009 que integrou ambas as modalidades. Fonte: pacote educabr2 para R, combinando as tabelas de matrícula presencial e a distância do Censo da Educação Superior do INEP."
    )
  ),
  script_path = here::here("posts", "educabr2-enrollment-reconstructed", "plot-pt.R")
)
