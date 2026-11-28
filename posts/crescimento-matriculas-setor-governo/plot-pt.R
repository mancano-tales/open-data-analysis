# ==============================================================================
# posts/crescimento-matriculas-setor-governo/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# crescimento-matriculas-setor-governo-pt/2026-10-26_1232_gerar_figuras_residuais_pt.R.
# Saida: output/figures/crescimento-matriculas-setor-governo-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "crescimento-matriculas-setor-governo", "plot.R"),
  figuras = list(
    `crescimento-matriculas-setor-governo` = list(
      caption = "Crescimento das matrículas na graduação por setor, Brasil, 1992–2024 (1992 = 100).",
      nota = "Matrícula total, privada e pública na graduação, inclusive a distância, cada uma indexada ao próprio nível de 1992 (1992 = 100); linha pontilhada em 100. Os números no fim de cada linha dão o índice de 2024. Os rótulos no topo indicam os mandatos presidenciais. Fonte: INEP --- Censo da Educação Superior: microdados (2009--2024) e tabelas publicadas da Sinopse (1995--2008); série histórica da FGV/IBRE (Kang, Paese e Felix 2021) para a matrícula total de 1992--1994 e Maduro Júnior (2007) para a divisão entre público e privado nesses anos."
    )
  ),
  script_path = here::here("posts", "crescimento-matriculas-setor-governo", "plot-pt.R")
)
