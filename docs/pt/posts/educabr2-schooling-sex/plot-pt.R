# ==============================================================================
# posts/educabr2-schooling-sex/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# educabr2-schooling-sex-pt/2026-10-26_1242_gerar_figuras_residuais_pt.R.
# Saida: output/figures/educabr2-schooling-sex-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "educabr2-schooling-sex", "plot.R"),
  figuras = list(
    `educabr2-schooling-sex` = list(
      caption = "Média de anos de estudo da população de 15 a 64 anos no Brasil por sexo, 1925–2015.",
      nota = "A faixa sombreada representa o hiato de escolaridade entre os sexos; sua cor muda quando o sinal se inverte. As mulheres brasileiras passaram de uma desvantagem persistente de escolaridade para uma vantagem duradoura ao longo do século XX, com o ponto de cruzamento em 1983 assinalado diretamente sobre a série. Fonte: pacote educabr2 para R, compilado a partir de Walter e Kang (2024)."
    )
  ),
  script_path = here::here("posts", "educabr2-schooling-sex", "plot-pt.R")
)
