# TechBrasil / PROPAG — contexto para agentes

> Ponto de entrada para qualquer pessoa (ou agente) que vá trabalhar neste repositório.
> Claude Code carrega este arquivo automaticamente. Leia também os documentos em `.claude/docs/`
> e registre cada sessão em `.claude/LOG.md`.
> Última revisão: 2026-12-01.

## Em uma frase

Ferramenta analítica interativa (app R Shiny), financiada e liderada pelo Banco Mundial com apoio da
FGV/DGPE, para apoiar governos estaduais no âmbito do **PROPAG / Juros por Educação**: planejamento
financeiro da adesão e identificação das áreas da Educação Profissional e Tecnológica (EPT) com maior
demanda por oferta.

- **Produto publicado:** https://datanalytics.worldbank.org/content/6604f317-d487-436a-b6b6-792369b341f0/
  (Posit Connect do Banco Mundial)
- **Código do app publicado:** `RShiny/Produtos2/BM_FGV_Propag2.R` (~7.800 linhas, 15 abas)
- **Situação (dez/2026):** projeto retomado para **atualizar os dados**. O bucket AWS S3
  `techbrazildata` deixa de ser usado; os dados passam para uma **pasta compartilhada no OneDrive**.
  O Git continua sendo o repositório de código.

## Documentação

| Arquivo | Conteúdo |
|---|---|
| [docs/01_projeto.md](docs/01_projeto.md) | Contexto institucional, marco legal, equipe, abas do app |
| [docs/02_estrutura_pastas.md](docs/02_estrutura_pastas.md) | Organização do repositório, scripts ativos x legado, ordem do pipeline |
| [docs/03_bases_de_dados.md](docs/03_bases_de_dados.md) | Bases brutas, arquivos que o app carrega, linhagem, lacunas conhecidas |
| [LOG.md](LOG.md) | Diário de sessões (o que foi feito, decisões, próximos passos) |

## Regras para trabalhar neste repositório

1. **Dados não vão para o Git.** O `.gitignore` exclui `rawdata/`, `working/`, `*.rda`, `*.csv`,
   `*.gpkg`, `*.zip`, `.env`. Os dados vivem na pasta do OneDrive (antes: S3), espelhando a estrutura
   `rawdata/` (bruto, somente leitura) → `working/` (processado).
2. **Nunca commitar credenciais** (`.env`, chaves AWS/OpenAI/Pinecone/Gemini). O arquivo
   `Configure_RShiny.R` (deploy no Posit Connect) é confidencial e foi removido do Git em 2026-12-01.
3. **Dados brutos são somente leitura.** Limpeza gera novos arquivos em `working/`.
4. **Antes de reexecutar uma etapa que sobrescreve saídas**, faça backup e compare depois (diff).
5. **Scripts ativos usam o sufixo `_01a`, `_02a`…** e cabeçalho padronizado em português
   (OBJETIVO / INSUMOS / SAÍDA / USO NAS ABAS). Versões novas recebem nova letra/número; código
   superado vai para `archived/`, não é apagado.
6. **Sincronização S3 embutida nos scripts:** quase todos os scripts em `prelims/` e `produtos_*/`
   têm funções `aws.s3` (download/upload condicional via `.env`). Isso precisa ser substituído por
   leitura da pasta do OneDrive — ainda **não** foi feito.
7. **Caminhos absolutos legados:** vários scripts (`produtos_qbq_cnct/`, `produtos/`,
   `prelims/rais/rais_download_finaljan10a.R`) usam `D:/Country/Brazil/TechBrazil/...` (máquina do
   Suhas). Tratar como caminho a parametrizar, não como caminho válido.
8. **Ao final de cada sessão**, adicione uma entrada em `.claude/LOG.md`. Se descobrir uma armadilha
   (variável enganosa, quirk de ambiente), registre-a na seção "Armadilhas conhecidas" abaixo.

## Ambiente

- R 4.4.1 (Windows): `"C:/Program Files/R/R-4.4.1/bin/Rscript.exe" script.R`. Os scripts assumem que o
  diretório de trabalho é a raiz do projeto (`TechBrazil.Rproj`).
- Pacotes do app: shiny, shinydashboard, shinyBS, tidyverse, DT, ggtext, scales, lubridate, patchwork,
  RColorBrewer, shinyjs, shinyWidgets, shinycssloaders, sf, leaflet, data.table, plotly, colorspace.
- Pipeline de IA (Python, `produtos_qbq_cnct/`): openai, pinecone, sentence-transformers
  (`intfloat/multilingual-e5-large`, GPU), pandas. Nomes curtos de CBO via Gemini pela API interna do
  Banco Mundial (`propag_cbo_short_names_gemini.py`).
- Deploy: Posit Connect (`datanalytics.worldbank.org`); os arquivos de dados precisam estar na mesma
  pasta do `BM_FGV_Propag2.R` no momento da publicação.

## Armadilhas conhecidas

- **O inventário de fev/2026 (`latex/2026/techbrazil_data_inventory.tex`) tem erros**: omite
  `dft_apl_MUN_final`, `apl_matri_UF/MUN` e `sf_regioes.gpkg`; cita scripts inexistentes
  (`rais_apo_04a.R`, `cnct1a.py`) e pastas erradas. Use `docs/03_bases_de_dados.md` como referência.
- **Quatro insumos do app não têm mais script gerador no repositório** (foram apagados, mas estão no
  histórico do Git): `df_cbocod_mun23/24`, `sf_regioes.gpkg`, `propag_ept_financeiro.rds`,
  `cbo_matching_result4.csv`. Detalhes em `docs/03_bases_de_dados.md`, seção 5.
- **Parte dos dados nunca esteve no S3** (RAIS `.7z` e `rais{ANO}.rda`, `cubes_{ANO}.rda`, PNAD
  `.rds`, `.pkl` do pipeline de IA). Estavam só no disco local do Suhas.
- **Convenção de nomes do Censo difere entre local e S3**: local `working/mec_inep/df_censoXX.rda`,
  S3 `working/mec_inep/censo_escolar_YYYY.rda`.
- **Dois scripts finais do matching**: `qbq_cnct_06a.R` (caminhos relativos, versão atual) e
  `qbq_cnct6a.R` (caminhos `D:/`, versão anterior).
- **População 15–19 na aba A2** é aproximada: coorte 15–17 + metade da coorte 18–21.
- `prelims/rais/rais_03a.R`, `produtos/peer_amazlegal_pop_01a.R` e `produtos/five_sectors_*` /
  `cbo_grande_grupo_*` pertencem a uma análise derivada (Belém / 5 setores prioritários), **não** ao app.
