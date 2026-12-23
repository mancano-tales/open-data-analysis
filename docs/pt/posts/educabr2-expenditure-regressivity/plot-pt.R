# ==============================================================================
# posts/educabr2-expenditure-regressivity/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# educabr2-expenditure-regressivity-pt/2026-11-29_2241_300_educabr2_appendix_figures.qmd.
# Saida: output/figures/educabr2-expenditure-regressivity-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "educabr2-expenditure-regressivity", "plot.R"),
  figuras = list(
    `educabr2-expenditure-regressivity` = list(
      caption = "Razão dupla do gasto público por estudante, educação terciária sobre ensino primário, Brasil, 1933–2010.",
      nota = "A razão dupla divide o gasto público por estudante da educação terciária pelo gasto por aluno nos anos iniciais do ensino fundamental (EF1). A linha pontilhada de referência indica paridade de gasto por estudante. Na escala logarítmica, a queda de 66\\texttimes{} em 1933 para menos de 9\\texttimes{} em 2010 abrange quase uma ordem de grandeza, mas o gasto jamais se aproximou da paridade: o viés elitista diagnosticado por Kang e Menetrier (2024), na tradição dos indicadores de Lindert, diminuiu sem desaparecer. Fonte: pacote educabr2 para R, compilado a partir de Kang e Menetrier (2024)."
    )
  ),
  script_path = here::here("posts", "educabr2-expenditure-regressivity", "plot-pt.R")
)
