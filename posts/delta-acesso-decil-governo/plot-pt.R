# ==============================================================================
# posts/delta-acesso-decil-governo/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# delta-acesso-decil-governo-pt/2026-11-30_0702_042C_Tese_Dotplot_Acesso.qmd.
# Saida: output/figures/delta-acesso-decil-governo-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "delta-acesso-decil-governo", "plot.R"),
  figuras = list(
    `delta-acesso-decil-governo` = list(
      caption = "Variação total da taxa de acesso à educação terciária por decil de renda e mandato presidencial, Brasil, 1992–2023.",
      nota = "Cada ponto é a variação, em pontos percentuais, da proporção de jovens de 18 a 24 anos que já tiveram acesso à educação terciária (matriculados, formados ou que deixaram o curso), do primeiro ano de um mandato presidencial ao do seguinte, com seu intervalo de confiança de 95\\%. A linha horizontal pontilhada separa a metade mais pobre (D1--D5) da metade mais rica (D6--D10). Os pontos são cinza quando o intervalo de confiança contém zero, isto é, quando a variação não se distingue de nenhuma ao nível de 5\\%, e azuis ou laranja quando marcam, respectivamente, ganhos ou perdas cujos intervalos estão inteiramente de um lado de zero. Cada painel de mandato usa uma única pesquisa nas duas pontas, a PNAD até 2015 e a PNAD Cont\\'{\\i}nua a partir de 2015, para que nenhuma diferença atravesse a troca de instrumento; 2015, coberto pelas duas, entra como PNAD no painel de Dilma I e como PNAD Cont\\'{\\i}nua no seguinte. Painel inferior direito: o período completo de 1992--2023, a única comparação que nenhuma pesquisa cobre sozinha. As variações descrevem quem entrou na educação terciária em cada mandato e não identificam o efeito das políticas de cada governo, porque dependem também da renda das famílias, da conclusão da educação básica e do ciclo econômico. Fonte: IBGE --- PNAD (1992--2015) e PNAD Contínua (2015--2023)."
    )
  ),
  script_path = here::here("posts", "delta-acesso-decil-governo", "plot-pt.R")
)
