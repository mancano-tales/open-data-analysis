# ==============================================================================
# posts/portas-renda-coortes-ead/plot-pt.R
#
# Versao em portugues da figura, como na dissertacao: roda o plot.R deste post
# com FIG_IDIOMA=en e traduz so o texto (shared-pipeline/utils/traduzir_figura_pt.R).
# Legenda e nota sao as do capitulo da dissertacao, copiadas do snapshot
# portas-renda-coortes-ead-in-matricula-pt/2026-10-26_1241_gerar_figuras_residuais_pt.R.
# Saida: output/figures/portas-renda-coortes-ead-in-matricula-pt/.
# ==============================================================================

source(here::here("shared-pipeline", "utils", "traduzir_figura_pt.R"), encoding = "UTF-8")

traduzir_figura_pt(
  gerador = here::here("posts", "portas-renda-coortes-ead", "plot.R"),
  figuras = list(
    `portas-renda-coortes-ead-in-matricula` = list(
      caption = "Probabilidade de ingresso na educação terciária por modalidade de ensino e decil de renda familiar per capita, contando apenas matrículas ativas na data do censo, Brasil, coortes de concluintes do ensino médio de 2013 e 2020.",
      nota = "Definição anterior de ingresso, mantida para comparação: apenas registros de matrícula indicados como ativos ou concluídos na data do censo (\\texttt{IN\\_MATRICULA} = 1) são contados; assim, quem ingressou e abandonou, trancou ou transferiu o curso no ano de entrada é contado como não ingressante. Nos demais aspectos, a figura é idêntica à do capítulo: cada barra representa a proporção do decil de renda de uma coorte que ingressou em até três anos, por modalidade; a porcentagem acima da barra é a participação da educação a distância entre os ingressantes do decil. Quando a mesma pessoa tem matrículas presencial e a distância no período, a segunda prevalece por convenção. A educação a distância não exige o ENEM para admissão; portanto, esta figura --- como as demais da série --- mede o ingresso entre participantes do ENEM, não na população: sabe-se que a cobertura sub-representa a educação a distância privada em cerca de um terço (0.68$\\times$ em 2022, ver Apêndice). Os decis são de renda familiar per capita, obtida pela divisão do ponto médio da faixa de renda familiar declarada no ENEM pelo ponto médio do grupo declarado de tamanho domiciliar; o denominador abrange todas as pessoas do decil, inclusive quem nunca ingressou. Células suprimidas: 0.49\\% (2013) e 0\\% (2020); as contagens são exatas salvo por essa supressão, de modo que não são desenhadas faixas de confiança. \\hyperref[sec-fignote-portas-renda-coortes-in-matricula]{Apêndice~\\ref*{sec-fignote-portas-renda-coortes-in-matricula}}. Fonte: INEP --- Censo Escolar, ENEM e Censo da Educação Superior, vinculados pelo CPF mascarado via SEDAP+."
    )
  ),
  script_path = here::here("posts", "portas-renda-coortes-ead", "plot-pt.R")
)
