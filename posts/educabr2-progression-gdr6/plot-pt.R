# ==============================================================================
# posts/educabr2-progression-gdr6/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# educabr2-progression-gdr6-pt/2026-10-26_1242_gerar_figuras_residuais_pt.R.
# Saida: output/figures/educabr2-progression-gdr6-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "educabr2-progression-gdr6", "plot.R"),
  figuras = list(
    `educabr2-progression-gdr6` = list(
      caption = "Razão de progressão entre séries (GDR6) em São Paulo e na Bahia, 1955–2010.",
      nota = "O indicador GDR6 serve de proxy para a retenção no ensino primário inicial (matrículas da 4ª à 6ª série em relação às da 1ª à 3ª série). A faixa cinza representa a distância entre S\\~ao Paulo e Bahia: ela se amplia ao longo das décadas desenvolvimentistas, atinge o pico em 1999 e só recua de forma substancial após as reformas da década de 1990. Fonte: pacote educabr2 para R, compilado a partir de Kang, Paese e Felix (2021)."
    )
  ),
  script_path = here::here("posts", "educabr2-progression-gdr6", "plot-pt.R")
)
