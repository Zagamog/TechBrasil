# 02 — Organização das pastas e do pipeline

Última revisão: 2026-12-01

## Visão geral

```
TechBrasil/                      (raiz do projeto, TechBrazil.Rproj; diretório de trabalho dos scripts)
├── .claude/                     documentação para agentes (este material) + LOG.md
├── RShiny/
│   ├── Produtos2/               ★ APP PUBLICADO: BM_FGV_Propag2.R + www/custom.css
│   │                              (os 40 arquivos de dados ficam aqui na hora do deploy, fora do Git)
│   ├── Produtos/                versão 1 do app (BM_FGV_Propag.R) + propag_ept_financeiro.rds (único dado no Git)
│   ├── AmazEduPopu1/, AmazEduPopu2/   protótipos: população / Amazônia Legal
│   ├── MEC_Cursos/              protótipo: explorador do CNCT (df_cnct2025a.rds está no Git)
│   ├── Municipio1/, TB_Municipio1/    protótipos: PIB municipal
├── prelims/                     ★ PREPARAÇÃO DE DADOS (bruto → working/)
│   ├── população/               pop00_70_01a.R
│   ├── municipios/              TB_municipios_01a.R, econ_dynam_01a.R
│   ├── mapas/                   codes_ibge_01a.R, labels_codes_ibge.R
│   ├── mec/                     prepara_censo_escolar_01a.R, prepara_censo_escolar_tecnico_01a.R,
│   │                            censo_garabed_01a.R, cnct_01a.R
│   ├── qbq/                     qbq_01a.R … qbq_04a.R, qbq_cnct_pipeline.Rmd/.html (documentação do matching)
│   ├── rais/                    rais_01a.R, rais_02a.R, rais_02b.R*, rais_03a.R*, rais_download_finaljan10a.R (legado)
│   ├── pnad/                    pnad_ocups_01a.R, pnad_ocups_01b.R
│   └── caged/                   caged_rais_01a.R, caged_rais_02a.R, caged_rais_demanda_01a.R*
├── produtos_censo/              agregações do Censo: matriculas_UF_01a.R (★ usado), matriculas1RINT/RINM/supl_tec* (não usados pelo app)
├── produtos_rais/               ★ APLs (rais_apo_*), modelo C4 (modelo_ept_01a.R, modelo_ept_03a.R); modelo_ept1a/1b/2a/3a = versões antigas
├── produtos_qbq_cnct/           ★ matching IA cursos ↔ ocupações (Python + R) e relatórios de validação humana
├── produtos_avila_vidal/        ★ avila_vidal_01a.R (cenários financeiros B1–B3)
├── produtos_fundeb/             simulação FUNDEB (exploratório, não usado pelo app)
├── produtos/                    análise derivada "5 setores prioritários" / Belém (não usada pelo app) + .pptx
├── latex/                       relatório final (LatHex_light/), inventário fev/2026 (2026/), rascunhos .docx (bin/)
├── seminarios/                  seminário Juros por Educação (maio/2024)
├── archived/                    código e imagens superados (inclui shiny_data_exports/ com CSVs antigos)
└── (fora do Git) rawdata/, working/, .env  → passam a viver na pasta compartilhada do OneDrive
```

`*` = script que não alimenta o app (análise paralela ou não executado; `rais_02b.R` traz a nota
"AS OF May 15, 2026 did not run this code").

## Camadas de dados (pasta do OneDrive, antes S3 `techbrazildata`)

```
rawdata/                 bruto, somente leitura
  ibge/  mec_inep/  mec_outros/  qbq/  cbo/  fgv/  mintraemp/  pnad/  rais/mintraemp_download/
working/                 processado
  ibge/ (inclui ibge/mapas/)  mec_inep/  mec_outros/  qbq/  rais/ (2023/, 2024/, 2025/, indices/)
  pnad/  fgv/  mintraemp/  lookup/  sqlite/
```

Os scripts usam caminhos **relativos à raiz do projeto** (`rawdata/...`, `working/...`). Basta que
essas pastas existam (ou sejam apontadas para o OneDrive) para que funcionem, depois de remover a
sincronização S3.

## Padrão dos scripts ativos

- Nome `<tema>_<NN><letra>.R` (ex.: `qbq_02a.R`). Nova versão = nova letra ou número.
- Cabeçalho em português: OBJETIVO, DADOS BRUTOS, INSUMOS, DADOS PROCESSADOS / SAÍDA, USO NAS ABAS.
  **Leia o cabeçalho antes de rodar qualquer script.** Ele é a melhor documentação local.
- Funções de sincronização S3 no topo (`sincronizar_s3`, comparação MD5 x ETag, `put_object`
  condicional). Credenciais em `.env` na raiz (`AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`,
  `AWS_DEFAULT_REGION`). **A substituir pela leitura do OneDrive.**

## Ordem de execução do pipeline (dependências)

Etapas com ⚠ não têm mais script no repositório (ver `03_bases_de_dados.md`, seção 5).

```
GEOGRAFIA E ECONOMIA
 1. prelims/municipios/TB_municipios_01a.R   → working/ibge/df_pibmunis.rda
 2. prelims/mapas/codes_ibge_01a.R           → working/ibge/df_codes_ibge.rda      (precisa de 1)
 3. prelims/municipios/econ_dynam_01a.R      → working/ibge/MUN_dyna02_21.rda      (precisa de 1)
 4. ⚠ regioes1a.R (apagado)                  → working/ibge/mapas/sf_regioes.gpkg

DEMOGRAFIA
 5. prelims/população/pop00_70_01a.R         → working/ibge/pop01_70b.rda

CENSO ESCOLAR
 6. prelims/mec/prepara_censo_escolar_01a.R  → working/mec_inep/df_censo07..24.rda
 7. produtos_censo/matriculas_UF_01a.R       → working/mec_inep/df_censo_UF.rda     (precisa de 2, 6)
 8. prelims/mec/censo_garabed_01a.R          → meta11a_opcoes.rda, Tecnico_Forma_Cursos_Garabed1.rda (precisa de 2, 7)
 9. prelims/mec/prepara_censo_escolar_tecnico_01a.R → df_censo_supl_tec23/24.rda

CNCT, QBQ, CBO
10. prelims/mec/cnct_01a.R                   → working/mec_outros/df_cnct2025a.rda
11. prelims/qbq/qbq_01a.R                    → working/qbq/qbq_ocup.rda, qbq_conhecimento1.rda, ...
12. prelims/qbq/qbq_02a.R                    → df_mat_uf/eixo/area/curso, df_exarcu, df_censo_notin_cnct,
                                               df_censo_supl_tec_4qbq            (precisa de 2, 9, 10, 11)
13. prelims/qbq/qbq_03a.R                    → working/qbq/qbq_ocup_cmento1.rda, cbo_familias.csv (precisa de 11)
14. produtos_qbq_cnct/propag_cbo_short_names_gemini.py → working/qbq/cbo_short_names.csv (→ .rda)
15. prelims/qbq/qbq_04a.R                    → df_cnct_cbo.rda, df_cnct2025b.rda/.pkl

MATCHING IA (produtos_qbq_cnct/, ver prelims/qbq/qbq_cnct_pipeline.html)
16. qbq_cnct1a.py → qbq_cnct1b.py → qbq_cnct2a/2b.py (Pinecone) → qbq_cnct3a.py → qbq_cnct4b.R
    → qbq_cnct5a.py → qbq_cnct5b.py / qbq_cnct5c.py → load_matches1a.R
    → qbq_cnct_06a.R                         → working/qbq/cnct_qbq_matches2.rda, qbq_cnct_matches2.rda
    Saídas já calculadas: não reexecutar sem necessidade (custo de API e GPU).

RAIS
17. prelims/rais/rais_01a.R                  → working/rais/{ANO}/rais{ANO}.rda (download manual via FTP)
18. prelims/rais/rais_02a.R                  → working/rais/rais_cbo6_uf{YY}.rda, rais_cbo4_uf{YY}.rda (precisa de 13, 17)
19. produtos_rais/rais_apo_01a.R             → working/rais/{ANO}/cubes_{ANO}.rda  (precisa de 2, 13, 17)
20. produtos_rais/rais_apo_01b.R             → working/rais/indices/dft_apl_MUN_2324.rda (+ diversidade/complexidade)
21. produtos_rais/rais_apo_02MUNI.R / _02UF.R → dft_apl_MUN_final.rda / dft_apl_UF_final.rda
22. produtos_rais/rais_apo_03MUNI.R / _03UF.R → apl_matri_MUN.rda / apl_matri_UF.rda (precisa de 8, 9, 16)

PNAD E INFORMALIDADE
23. prelims/pnad/pnad_ocups_01a.R            → rawdata/pnad/pnadc_q2_{ANO}.rds
24. prelims/pnad/pnad_ocups_01b.R            → working/pnad/df_pnadc_occ.rda (precisa de cbo_matching_result4.csv ⚠)
25. ⚠ produtos_rais/rais_apo4a.R (apagado)   → working/rais/df_cbocod_mun23/24.rda (precisa de 19, 24)

MODELO C4
26. produtos_rais/modelo_ept_01a.R           → working/rais/df_model_ept1a.rda   (precisa de 1, 8, 12)
27. produtos_rais/modelo_ept_03a.R           → working/rais/df_residuals_ols.rda

CAGED / ESCASSEZ
28. prelims/caged/caged_rais_01a.R           → working/mintraemp/rais_caged_cbo6_mun_2020_2024.rda
29. prelims/caged/caged_rais_02a.R           → caged_rais_cnct_2020_2024_shiny.rda, df_ranking_cursos_caged_rais.rda

FINANÇAS
30. produtos_avila_vidal/avila_vidal_01a.R   → working/fgv/df_2a … df_4b, df_nd, dfcen_val
31. ⚠ divida1b.py (apagado)                  → propag_ept_financeiro.rds (cópia no Git em RShiny/Produtos/)

DEPLOY
32. Copiar os 40 arquivos para RShiny/Produtos2/ e publicar no Posit Connect.
```
