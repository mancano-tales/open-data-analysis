# ==============================================================================
# posts/percentil-medio-funil/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# percentil-medio-funil-pt/2026-10-26_1232_gerar_figuras_residuais_pt.R.
# Saida: output/figures/percentil-medio-funil-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "percentil-medio-funil", "plot.R"),
  figuras = list(
    `percentil-medio-funil` = list(
      caption = "Percentil médio de renda dos concluintes do ensino médio e dos ingressantes na educação terciária, 18 a 24 anos, Brasil, 1992–2025.",
      nota = "Posição média ponderada, em percentis da distribuição da renda domiciliar per capita da coorte de 18 a 24 anos, de quem concluiu o ensino médio (círculos) e de quem ingressou alguma vez na educação terciária (triângulos); a coorte inteira está, por construção, no percentil 50. O índice de concentração de um resultado binário é o dobro da distância entre o seu grupo e o percentil 50: a distância entre a linha pontilhada e os círculos é a parcela da elegibilidade da Figura~\\ref{fig-wagstaff-decomposicao-funil}, e a distância entre círculos e triângulos, a parcela da transição. Os rótulos no topo indicam os mandatos presidenciais. \\hyperref[sec-fignote-wagstaff-decomposicao-funil]{Apêndice~\\ref*{sec-fignote-wagstaff-decomposicao-funil}}. Fonte: IBGE --- PNAD (1992--2015) e PNAD Contínua (2016--2025)."
    )
  ),
  script_path = here::here("posts", "percentil-medio-funil", "plot-pt.R")
)
