# ==============================================================================
# posts/educabr2-enrollment-sources/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# educabr2-enrollment-sources-pt/2026-11-04_1640_gerar_figuras_residuais_pt.R.
# Saida: output/figures/educabr2-enrollment-sources-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "educabr2-enrollment-sources", "plot.R"),
  figuras = list(
    `educabr2-enrollment-sources` = list(
      caption = "Matrículas na educação terciária no Brasil, 1907–2024: série harmonizada e fontes concorrentes.",
      nota = "A linha azul encadeia as cinco fontes segundo a hierarquia de deduplicação do pacote (prevalece a fonte oficial mais desagregada). Os pontos cinzas mostram todas as estimativas concorrentes. O eixo vertical é logarítmico: a matrícula cresceu cerca de mil vezes ao longo do século. Fonte: pacote educabr2 para R (v0.2.0), a partir de dados de IBGE, Maduro Jr., Kang et al. e INEP."
    )
  ),
  script_path = here::here("posts", "educabr2-enrollment-sources", "plot-pt.R")
)
