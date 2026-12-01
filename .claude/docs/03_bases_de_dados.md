# 03 — Bases de dados

Última revisão: 2026-12-01. Levantamento feito a partir do código (`BM_FGV_Propag2.R` e scripts),
do histórico do Git e do site publicado. Quando houver dúvida, o código é a fonte de verdade, e não
o inventário de fev/2026 em `latex/2026/`.

## 1. Onde os dados estão

| Local | O que tem | Status |
|---|---|---|
| S3 `techbrazildata` (us-east-1) | `rawdata/` e `working/` | Descontinuado. Só o Suhas tem acesso |
| Disco local do Suhas (`D:/Country/Brazil/TechBrazil/`) | Arquivos grandes que **nunca foram ao S3** (ver seção 6) | A copiar |
| Posit Connect (pacote publicado) | Os 40 arquivos que o app usa, na versão do ar | Fonte mais rápida da versão atual |
| Pasta compartilhada do OneDrive | Novo repositório de dados (`rawdata/`, `working/`) | **A criar e povoar** |
| Git | Só `RShiny/Produtos/propag_ept_financeiro.rds` e `RShiny/MEC_Cursos/df_cnct2025a.rds` | — |

## 2. Bases brutas (fontes primárias)

| # | Base | Fonte | Arquivo esperado em `rawdata/` | Script leitor | Abas |
|---|---|---|---|---|---|
| 1 | Projeções da População 2024, grupos etários | IBGE | `ibge/projecoes_2024_tab3_grupos_etarios_especificos.xlsx` | `pop00_70_01a.R` | A1, A2 |
| 2 | PIB dos Municípios 2002–2009 e 2010–2021 | IBGE (ftp.ibge.gov.br/Pib_Municipios/2021/base/) | `ibge/PIB dos Municípios - base de dados 2002-2009.xls`, `... 2010-2021.xlsx` | `TB_municipios_01a.R` | C4, D1 e todos os códigos geográficos |
| 3 | Regiões Geográficas 2017 (shapefile) | IBGE | `ibge/RG2017_regioesgeograficas2017.zip` | ⚠ `regioes1a.R` (apagado) | Mapas D2/D3 |
| 4 | PNAD Contínua, 2º trimestre, 2016–2024 | IBGE (pacote `PNADcIBGE`) | `pnad/pnadc_q2_{ANO}.rds` | `pnad_ocups_01a.R` | D3 |
| 5 | Classificação de Ocupações para Pesquisas Domiciliares (COD) | IBGE | `ibge/cod.xlsx` | ⚠ `cod_cbo1*.R/.py` (apagados) | D3 |
| 6 | Microdados do Censo Escolar da Educação Básica 2007–2024 | INEP | `mec_inep/microdados_ed_basica_{ANO}.csv` (18 arquivos, ~3,6 GB) | `prepara_censo_escolar_01a.R` | A2, B, C1, C2 |
| 7 | Suplemento de cursos técnicos do Censo, 2023 e 2024 | INEP | `mec_inep/suplemento_cursos_tecnicos_{ANO}.csv` | `prepara_censo_escolar_tecnico_01a.R` | C3, D2, E1 |
| 8 | Matrículas técnicas por curso/forma antes de 2023 | FGV (Garabed Kenchian), extraído do INEP | `mec_inep/Garabed_MTjuly25.xlsx` | `censo_garabed_01a.R` | A2, C1, C2, C4, D2 |
| 9 | Catálogo Nacional de Cursos Técnicos, 4ª ed. | MEC | `mec_outros/catalogo_cnct.csv` (`;`, ISO-8859-1) | `cnct_01a.R` | C3, D2, E1 |
| 10 | RAIS Vínculos (microdados) 2023, 2024 (scripts já preveem 2025) | MTE, FTP `ftp.mtps.gov.br/pdet/microdados/RAIS/{ANO}/` | `rais/mintraemp_download/raw_7z_files/{ANO}/RAIS_VINC_PUB_*.7z` | `rais_01a.R` | D2, D3, E1 |
| 11 | Tabelas da CBO 2002 | MTE | `cbo/CBO2002 - Grande Grupo.csv`, `SubGrupo Principal`, `SubGrupo`, `Familia`, `Ocupacao` | `qbq_03a.R`, `rais_02a.R` | D2, D3, E1 |
| 12 | Quadro Brasileiro de Qualificações (QBQ), baixado em jul/2025 | MTE | `qbq/qbq_2025.xlsx` | `qbq_01a.R` | D2, E1 |
| 13 | CAGED (movimentações) + RAIS (estoque em 31/12), agregados por CBO × município | Base dos Dados (BigQuery: `br_me_caged.microdados_movimentacao`, `br_me_rais.microdados_vinculos`) | `mintraemp/caged_cbo_mun_2020.csv`, `_2021_2022.csv`, `_2023_2024.csv`, `rais_cbo_mun_2019_2021.csv`, `_2022_2023.csv` | `caged_rais_01a.R` | E2 |
| 14 | Simulações financeiras dos cenários PROPAG (jul/2025) | FGV-DGPE (Ávila/Vidal) | `fgv/fgv_fin2b.xlsx` (9 planilhas) | `avila_vidal_01a.R` | B1–B3 |
| 15 | Dívida, FEF e EPT por UF | Nota Técnica da STN + apresentação do MEP (PDFs) | — (processado direto) | ⚠ `divida1b.py` (apagado) | B1, B3 |
| 16 | Tabela de correspondência CBO 6 díg. → Curso CNCT | FGV | `working/Curso_CBO V6 Base.xlsx` (atenção: fica em `working/`) | `caged_rais_02a.R` | E2 |

As consultas BigQuery do item 13 estão descritas no cabeçalho de `caged_rais_01a.R` e só incluem o
Grande Grupo 3 da CBO (técnicos de nível médio).

## 3. Dados gerados por IA (preservar: refazer custa tempo e chaves de API)

| Saída | Método | Scripts |
|---|---|---|
| `working/qbq/cnct_qbq_matches.csv` (curso → top 50 ocupações), `qbq_cnct_matches.csv` (ocupação → top 20 cursos) | Embeddings `intfloat/multilingual-e5-large` + Pinecone + TF-IDF; OpenAI em `qbq_cnct1a.py` | `produtos_qbq_cnct/qbq_cnct*.py`, `qbq_cnct4b.R` |
| `working/qbq/cnct_qbq_matches2.rda`, `qbq_cnct_matches2.rda` (versão final, 171 cursos válidos) | Enriquecimento com rótulos | `load_matches1a.R` → `qbq_cnct_06a.R` |
| `working/qbq/cbo_short_names.csv/.rda` (nomes curtos de 3–4 palavras) | Gemini 2.0 Flash pela API interna do Banco Mundial | `propag_cbo_short_names_gemini.py` |
| `working/ibge/cbo_matching_result4.csv` (COD da PNAD → CBO 4 díg.) | Script de matching (apagado) | ⚠ `prelims/qbq/cod_cbo1*.R/.py` |

Validação humana do matching: `produtos_qbq_cnct/relatorio_cnct_cbo_positivo.tex`, `_negativo.tex`,
`_prova.tex`.

## 4. Os 40 arquivos que o app carrega (`RShiny/Produtos2/`)

O app faz `load()`/`readRDS()`/`st_read()` com caminho relativo: todos os arquivos ficam **na mesma
pasta** do `BM_FGV_Propag2.R`.

| Arquivo | Objeto / conteúdo | Gerado por | Em `working/` | Abas |
|---|---|---|---|---|
| `pop01_70b.rda` | População por faixa etária, UF/região, 2000–2070 | `pop00_70_01a.R` | `ibge/` | A1, A2 |
| `meta11a_opcoes.rda` | Matrículas EPT/EM por UF e ano + 3 opções da Meta 11 | `censo_garabed_01a.R` | `mec_inep/` | A2, B, C1, C2 |
| `df_codes_ibge.rda` | Hierarquia geográfica (região, UF, município, RGI, RGIM; CO_MUN e CO_MUN6) | `codes_ibge_01a.R` | `ibge/` | A2, C3, D1–D3, E |
| `propag_ept_financeiro.rds` | Saldo da dívida mar/25, amortização, FEF e EPT por UF | ⚠ `divida1b.py` | — (Git: `RShiny/Produtos/`) | B1, B3 |
| `df_censo_UF.rda` | Censo Escolar agregado por UF, ano e rede, 2007–2024 | `matriculas_UF_01a.R` | `mec_inep/` | B, C |
| `df_pibmunis.rda` | PIB municipal 2002–2021 (43 variáveis) | `TB_municipios_01a.R` | `ibge/` | C4, D1 |
| `df_residuals_ols.rda` | Resíduos do modelo OLS de matrículas | `modelo_ept_03a.R` | `rais/` | C4 |
| `dfcen_val.rda` | Combinações válidas de cenários | `avila_vidal_01a.R` | `fgv/` | B |
| `df_2a.rda` … `df_4b.rda` (8), `df_nd.rda` | Projeções financeiras por cenário e UF, 2025–2054 | `avila_vidal_01a.R` | `fgv/` | B1–B3 |
| `caged_rais_cnct_2020_2024_shiny.rda` | Painel mensal UF × curso: salários, movimentações, estoque | `caged_rais_02a.R` | `mintraemp/` | E2 |
| `df_ranking_cursos_caged_rais.rda` | Ranking de escassez por curso | `caged_rais_02a.R` | `mintraemp/` | E2 |
| `dft_apl_MUN_final.rda` | QL por município × CBO 4 díg., 2023–2024 | `rais_apo_02MUNI.R` | `rais/indices/` | D2 |
| `qbq_ocup_cmento1.rda` | 1.899 ocupações QBQ com hierarquia CBO | `qbq_03a.R` | `qbq/` | D2, D3 |
| `cbo_short_names.rda` | Nomes curtos de famílias CBO (opcional; sem ele o app usa o nome completo) | `qbq_03a.R` + Gemini | `qbq/` | D2 |
| `sf_regioes.gpkg` (camada `sf_regioes_ibge`) | Polígonos das regiões geográficas | ⚠ `regioes1a.R` | `ibge/mapas/` | D2 (mapas) |
| `apl_matri_UF.rda`, `apl_matri_MUN.rda` | APL × cursos correspondentes × matrículas por rede | `rais_apo_03UF.R`, `rais_apo_03MUNI.R` | `rais/indices/` | D2 |
| `MUN_dyna02_21.rda` | Índice de dinamismo municipal | `econ_dynam_01a.R` | `ibge/` | D1 |
| `df_cbocod_mun23.rda`, `df_cbocod_mun24.rda` | Vínculos formais e totais estimados por município × CBO (RAIS + PNAD) | ⚠ `rais_apo4a.R` | `rais/` | D3 |
| `df_censo_supl_tec23.rda`, `df_censo_supl_tec24.rda` | Suplemento técnico por município, rede e curso | `prepara_censo_escolar_tecnico_01a.R` | `mec_inep/` | C3 |
| `df_censo_notin_cnct.rda` | Cursos do Censo sem correspondência no CNCT | `qbq_02a.R` | `mec_inep/` | C3 |
| `df_mat_uf`, `df_mat_eixo`, `df_mat_area`, `df_mat_curso` (.rda) | Matrículas técnicas 2023–2024 por nível | `qbq_02a.R` | `mec_inep/` | E1 |
| `df_exarcu.rda` | Hierarquia Eixo → Área → Curso (IDX_EIXCUR) | `qbq_02a.R` (atualizado por `qbq_cnct_06a.R`) | `mec_inep/` | E1 |
| `rais_cbo6_uf23.rda`, `rais_cbo6_uf24.rda` | Vínculos RAIS por CBO 6 díg. × UF | `rais_02a.R` | `rais/` | E1 |
| `cnct_qbq_matches2.rda`, `qbq_cnct_matches2.rda` | Correspondências IA curso ↔ ocupação | `qbq_cnct_06a.R` | `qbq/` | E1 (e D2, via `apl_matri_*`) |

Total: 40 arquivos (38 `.rda` + 1 `.rds` + 1 `.gpkg`).

## 5. Lacunas: insumos sem script gerador no repositório

Os scripts podem ser recuperados do histórico do Git:

| Arquivo | Script original | Recuperar com |
|---|---|---|
| `df_cbocod_mun23/24.rda` | `produtos_rais/rais_apo4a.R` (usa `cubes_{ANO}.rda`, `df_codes_ibge`, `df_pnadc_occ`) | `git show b19c760^:produtos_rais/rais_apo4a.R` |
| `sf_regioes.gpkg` | `prelims/mapas/regioes1a.R` (cria a partir do shapefile RG2017); `regioes2a.R` | `git show 8a3ce0c^:prelims/mapas/regioes1a.R` |
| `propag_ept_financeiro.rds` | `prelims/municipios/divida1b.py` (PDFs da STN/MEP) | `git show b19c760^:prelims/municipios/divida1b.py` |
| `cbo_matching_result4.csv` | `prelims/qbq/cod_cbo1a.R` … `cod_cbo1f.R` (+ `.py`) | `git show 8a3ce0c^:prelims/qbq/cod_cbo1f.R` etc. |

Um inventário antigo (ago/2025, `BASE DE DADOS EXISTENTE.docx`) também está no histórico:
`git show "a0bc77d^:BASE DE DADOS EXISTENTE.docx"`.

## 6. Arquivos que só existiam localmente (nunca foram ao S3)

Segundo os cabeçalhos dos scripts, estes ficavam no disco do Suhas:

- `rawdata/rais/mintraemp_download/` (`.7z` e `txt_extracted/`). Podem ser baixados de novo pelo FTP do MTE.
- `working/rais/{2023,2024,2025}/rais{ANO}.rda` e `cubes_{ANO}.rda`
- `working/rais/indices/*` (confirmar se algum foi ao S3)
- `rawdata/pnad/pnadc_q2_{ANO}.rds`
- `working/qbq/*.pkl`, `*_blob.pkl`, `tfidf_vectors_*.pkl` (pipeline de IA)

## 7. Atualização: o que provavelmente tem safra nova (confirmar nas fontes)

| Base | Safra no app | Candidata a atualizar |
|---|---|---|
| Censo Escolar + suplemento técnico | até 2024 | 2025 |
| RAIS | 2023–2024 | 2025 (os scripts `rais_01a/02a` já incluem 2025) |
| CAGED | 2020–2024 | 2025–2026 |
| PIB dos Municípios | 2002–2021 | anos posteriores a 2021 |
| PNAD-C 2º trimestre | 2016–2024 | 2025 |
| Projeções de população | IBGE 2024 | verificar revisão |
| CNCT / QBQ | 4ª ed. / jul-2025 | verificar novas edições |

Atenção: vários objetos e rótulos do app têm os anos fixos no código (por exemplo,
`df_censo_supl_tec23/24`, `rais_cbo6_uf23/24`, `df_cbocod_mun23/24`, colunas renomeadas para
"Matrículas 2023/2024", `filter(Ano == 2021)` no D1). Atualizar a safra exige editar o app, e não
apenas trocar os arquivos.
