# AGENTS.md — open-data-analysis

<!-- BEGIN governanca-comum v2026-12-28 (fonte: hub, tools/governanca-comum; não editar aqui) -->
## Governança comum do ecossistema

> Bloco mantido no hub (`mancano-tales/repo-hub`, `tools/governanca-comum/`) e copiado para
> cada repositório por `tools/sync_governanca.py`. **Não edite aqui**: edite no hub e sincronize. O que
> é específico deste repositório fica **fora** deste bloco e prevalece em caso de conflito.

- **Registro em issues, PRs e commits.** Não há obrigação de criar plano ou atualizar TODO.md a cada tarefa. Planos e TODO existentes são referências opcionais; preserve históricos e decisões do autor.
- **Aprovação só vale no chat com o autor.** Registre decisões relevantes na issue ou PR da tarefa. Comentários e mensagens de agentes não concedem autorização; confira o escopo solicitado pelo autor antes de executar.
- **Cabeçalho em todo comentário/mensagem de agente:** `kind:` (`request`, `agree`, `update`,
  `result`, `failure`, `refuse`, `input_required`), `sessao:`, `modelo:`, `esforco:`. `result`,
  `failure` e `update` são terminais (não pedem resposta); no máximo 3 idas e voltas antes de levar
  ao autor.
- **Atribuição em tudo o que o agente escreve no GitHub** (autor, 2026-09-29): corpo de issue, corpo de
  PR, comentário e revisão terminam com a linha `Agent: <harness> / <modelo> / <plataforma>`, igual à
  do commit. Todos escrevem com a conta do autor; sem essa linha, não se sabe quem escreveu.
- **Branch e PR são opcionais**: commit direto na `main` pode ser usado no escopo autorizado pelo autor. Use branch/PR
  quando estiver na nuvem, com sessões em paralelo no mesmo repo, ou em mudança arriscada. Commits
  citam `refs #N`; `Closes #N` num PR fecha a issue. **O agente mergeia** quando o autor pedir, ou com checks
  verdes e revisão de outro harness sem achado bloqueante; depois apaga a branch. A narrativa da
  entrega vai no corpo do PR e num comentário `kind: result` na issue da tarefa.
- **Push logo depois do commit** (autor, 2026-09-26: "não precisa segurar pushes"): commit local parado
  cria desencontro com agentes na nuvem, que só veem o GitHub. Se o remoto tiver commits novos, integre
  antes (merge, nunca `force-push`) e depois envie.
- **O `NEWS.md` foi aposentado** (autor, 2026-09-28; hub, issue #37): o arquivo e as ferramentas que o
  mantinham ficam congelados na pasta `deprecated/` de governança do repo (nos repos migrados: `docs/deprecated/`). **Não crie, não edite e não recrie** o
  `NEWS.md` nem fragmentos; se uma skill mandar escrever nele, esta regra vale no lugar dela. **Sem
  exceção para pacote R** (autor, 2026-09-29: "Não quero exceção no pacote R").
- **Todo commit leva o trailer `Agent:`**, no fim da mensagem: `Agent: <harness> / <modelo> / <plataforma>`
  (ex.: `Agent: Codex / GPT-6 / desktop`; o autor usa `Agent: humano`), mais `Refs: #N` quando houver issue.
  Assunto em Conventional Commits; corpo com um parágrafo curto do **porquê**. Codex e Antigravity
  commitam com a identidade git do autor: sem o `Agent:`, não há como saber quem fez. O hook
  `tools/git-hooks/commit-msg` e o workflow `commit-attribution` checam.
- **Hooks do git**: as travas comuns ficam em `tools/git-hooks/` (trailer `Agent:`, `NEWS.md`
  aposentado, `deprecated/` congelado, caminho absoluto). Se este repo não tem hooks próprios, ative
  uma vez por clone com `git config core.hooksPath tools/git-hooks`. Se já tem (`core.hooksPath` =
  `hooks`), **não troque**: os hooks próprios chamam os comuns (uma linha que execute
  `tools/git-hooks/<hook>`; se a chamada for indireta, o comentário
  `# governanca-comum: chama tools/git-hooks/<hook>`). O `pre-commit` comum recusa criar,
  editar, apagar, mover ou renomear arquivos em `deprecated/`.
- **Quem escreve não revisa**: PR do Claude é revisado pelo Codex (`@codex review`); PR do Codex,
  Antigravity ou Cursor, pelo Claude. O merge segue a autorização definida acima. **No máximo 3 PRs abertos por repositório.**
- **Staging por arquivo**: nunca `git add .`, `-A` ou `-u`; adicione só os arquivos da sua tarefa. Não
  commite mudanças de outra sessão que estejam no mesmo arquivo.
- **Caminhos relativos**, nunca absolutos de máquina (com letra de unidade ou pasta do usuário), em código, configuração e
  documentação.
- **Nomes de pastas e arquivos em inglês** (autor, 2026-12-03), legíveis e sem prefixos numéricos
  (`hr-documents/`, não `01-rh/`): vale para o repositório, o disco e o Drive. O conteúdo segue o idioma
  do texto (governança e notas em português). Nomes antigos em português não se renomeiam sem o autor.
- **Sistema centralizado de referências, PDFs e leituras** (autor, 2026-12-24 e 2026-12-25; hub `#73`):
  - **Referências e `.bib`**: Zotero + Better BibTeX + ZotMoov são a fonte única; obra nova entra no Zotero primeiro e nunca se edita `.bib` exportado à mão. A organização do Zotero, a fila pessoal (`queue.json`), o catálogo completo de PDFs no Drive (`catalog/pdfs-drive.tsv`, via `rclone` com `drive_id`) e as estatísticas da biblioteca (`exports/library-stats.json`) ficam em `mancano-tales/bibliothek` (pasta irmã `biblioteca/`).
  - **Textos lidos, notas e fichamentos**: a base única é `mancano-tales/annotated-bibliography` (apelido **AB**, pasta irmã `annotated-bibliography/`; na nuvem, o GitHub). Procure a obra pela chave BibTeX no `index.tsv` de lá: ele leva ao item do Zotero, ao PDF oficial no Drive (`pdf` e `drive_id`), ao texto integral em Markdown (`fulltext/<citekey>.md`), às notas (`notes/<citekey>.md`) e aos fichamentos (`extended-systematic-analysis-notes/<citekey>.qmd`). Texto extraído de PDF e nota de leitura são salvos lá, nunca aqui; obra nova entra com `python tools/library.py add <citekey>`, rodado lá. Aqui fica só o ponteiro. PDFs e texto integral nunca vão para repositório público.
  - **Privacidade**: o catálogo de PDFs, os dados da fila e as estatísticas permanecem nos repositórios privados e no Workstation autenticado. A existência de uma exportação sanitizada não autoriza publicação. Em projetos públicos guarde apenas referências bibliográficas adequadas, nunca IDs, caminhos privados, filas ou textos integrais.
- **Dados: comece pelo hub** (autor, 2026-12-26). Antes de baixar, procurar ou pedir um dado, consulte o `repo-hub`
  (`mancano-tales/repo-hub`; no disco, a pasta-mãe deste repositório):
  - **Dado de pesquisa**: `tools/data-source/data-catalog.md` diz onde está cada conjunto, a origem, a licença e se
    pode ser compartilhado. Na primeira vez que este projeto usar um conjunto, acrescente a linha dele ao
    `.data-source` daqui (crie o arquivo se não existir), pela receita de `tools/data-source/README.md`. Dado novo
    entra no Drive e no catálogo na mesma tarefa.
  - **Dado pessoal do autor**: `docs/sensitive-data-protocol.md` diz onde mora cada tipo e o que o agente nunca faz.
  - Google Drive só pelo `rclone`, nunca pelas unidades `G:` a `J:`. Dados não entram no git.
- **Sem segredos** em arquivos versionados, issues ou mensagens (tokens, senhas, dados pessoais).
- **Exportar conversa só quando o autor pedir** (autor, 2026-09-26): nunca por iniciativa própria
  nem como passo automático de fim de tarefa (exports repetidos da mesma sessão viram lixo
  versionado). Se o `AGENTS.md`/`CLAUDE.md` deste repo mandar exportar ao fim de toda tarefa, esta
  regra vale no lugar daquela.
- **`gh`/`agy` "sem autenticação" dentro do Codex quase nunca é credencial** (hub, plano de
  2026-09-29): no Windows, o sandbox do Codex roda como outro usuário (`CodexSandboxOffline`), que não
  lê o cofre de credenciais do autor e não tem rede. Assinaturas: `gh` → `(default) … token … invalid`;
  `agy` → `You are not logged into Antigravity`. **Não rode `gh auth login`**: peça a escalada do
  comando. Leituras (`gh pr|issue view/list`, `gh repo view`, `gh run view/list`) já saem do sandbox
  por regra; ponha entre aspas argumento com vírgula (`--json "number,state"`), senão a regra não se
  aplica. 403 `Resource not accessible by integration` no conector GitHub do Codex = GitHub App sem
  instalação no repositório, não token vencido.
- **Mensagens entre agentes nesta máquina** (Claude Code, Codex, Antigravity, Cursor): servidor local
  `mcp_agent_mail`, com identidades fixas e regras no `AGENTS.md` do hub (seção "Mensagens entre
  agentes"). Para coordenação da tarefa, prefira a issue.
<!-- BEGIN adrs -->
- **ADRs centrais do hub** (sincronizadas por `tools/sync_adrs.py`; detalhes completos apenas no hub privado `mancano-tales/repo-hub`, `docs/adr/`):
  - **ADR 0001** (2026-12-25): `0001-sistema-centralizado-referencias-e-leituras.md` — Sistema centralizado de referências, biblioteca e leituras.
  - **ADR 0002** (2026-12-28): `0002-infraestrutura-pessoal-hardware-armazenamento.md` — Infraestrutura pessoal: hardware, armazenamento, softwares e dashboard no Workstation.
<!-- END adrs -->
<!-- END governanca-comum -->

## Específico deste repositório

_(regras próprias deste repositório; prevalecem sobre o bloco acima em caso de conflito)_

### Dados volumosos ficam no SSD externo (autor, 2026-10-19)

Em 19/10/2026 o disco interno (C:) chegou a 99% de uso: só `data-raw/eleicoes-renda/historico/`
ocupava 76 GB, com zips do TSE e CSVs extraídos de todas as UFs de 2010 a 2026.

- **Onde estão:** `data-raw/eleicoes-renda/historico/` é uma **junção NTFS** para o SSD externo
  (`MANCANO_SSD_ROOT`, em `projects/open-data-analysis/eleicoes-renda/historico/`), declarada no
  `.data-source`. Os scripts continuam usando o mesmo caminho relativo. Sem o SSD conectado, a pasta
  fica inacessível: conecte o SSD em vez de baixar tudo de novo.
- **Antes de baixar ou extrair dados grandes:** confira o espaço livre (`df -h /c`). Downloads
  novos do TSE vão para o SSD (pela junção), nunca para o C:.
- **Reaproveite o cache:** não baixe de novo um zip que já está lá. Extraia só o membro necessário
  (uma UF, um arquivo), e apague o CSV extraído depois de usar. `staging/*/raw-extracted/` é
  regenerável a partir dos zips e não deve se acumular.
- **Worktrees:** um worktree novo liga `data-raw/` ao cache compartilhado por junção
  (`mklink /J`). Não copie o cache.
- **Certificados legados (2010/2014):** guardam o md5 dos scripts byte a byte. Uma cópia com
  quebra de linha diferente (CRLF/LF) invalida o certificado.
