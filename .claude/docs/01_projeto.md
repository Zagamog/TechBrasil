# 01 — O projeto

Última revisão: 2026-12-01

## Objetivo

Assessoria técnica do **Banco Mundial** (com apoio da **FGV-DGPE**) a governos estaduais brasileiros
no contexto do **PROPAG** (Programa de Pleno Pagamento de Dívidas dos Estados) e da iniciativa
**Juros por Educação**. Na adesão, o estado pode reduzir os juros da dívida com a União se aplicar
recursos em Educação Profissional e Tecnológica (EPT) de nível médio, conforme um Plano de Aplicação.

A ferramenta responde a duas perguntas dos estados:

1. **Financeira:** quanto cada cenário de adesão (abatimento, aporte ao FEF, investimento, juros)
   custa e libera ao longo do tempo?
2. **Educacional:** onde e em quais cursos técnicos a oferta de EPT precisa crescer, considerando a
   Meta 11 do PNE, a demografia e a demanda do mercado de trabalho (justificativa exigida pelo
   Art. 71, §6º, III do Decreto 12.433/2025)?

## Marco normativo (registrado em fev/2026)

- Lei Complementar nº 212/2025 (13 jan): institui o PROPAG
- Decreto nº 12.433/2025 (14 abr): regulamenta a LC 212 e institui o Juros por Educação (Arts. 68–77)
- Portaria MF nº 2.899/2025 (27 nov): adesão, dívidas, ativos, FEF, prestação de contas
- Portaria MF nº 3.066/2025 (11 dez): complementa a operacionalização do FEF e prazos
- Portaria MEC nº 930/2025 (30 dez): metas, ofertas EPTNM, PNEPT
- Portaria STN/MF nº 369/2026 (11 fev): modelo de demonstrativo de comprovação de aplicação

O período de adesão terminou em 31/12/2025. As abas financeiras (B) continuam úteis para entender
os cenários escolhidos pelos estados.

## Produto: app Shiny com 15 abas

URL: https://datanalytics.worldbank.org/content/6604f317-d487-436a-b6b6-792369b341f0/
Código: `RShiny/Produtos2/BM_FGV_Propag2.R`. Em 2026-12-01 o site publicado tinha exatamente as
mesmas abas do código no repositório.

| Aba | Tema | O que mostra | Safra dos dados no site (dez/2026) |
|---|---|---|---|
| Introdução | — | Navegação e descrição das abas | — |
| A1. Transição Demográfica | Demografia | Projeções populacionais por faixa etária, por região/UF; cruzamento 0–14 x 60+ | 2000–2070 (projeções IBGE 2024) |
| A2. EPT e População | Demografia | População 15–19 x matrículas EPT/Ensino Médio; Meta 11 do PNE | 2007–2035 |
| B1. Financiamento PROPAG | Finanças | Dívida e fluxos com e sem adesão | Saldo mar/2025; projeções 2025–2054 |
| B2. Retorno FEF | Finanças | Contribuição ao Fundo de Equalização Federativa x aportes recebidos | 2025–2054 |
| B3. Financiamento (Comparativo) | Finanças | Comparação entre UFs | idem |
| C1. Oferta EPT (Futuro) | Oferta EPT | Matrículas x Meta 11 (3 opções de cálculo) | Censo 2007–2024; meta 2030 |
| C2. Oferta EPT (Planificação) | Oferta EPT | Crescimento necessário para atingir a meta | idem |
| C3. Oferta EPT (Redes) | Oferta EPT | Matrículas por eixo, área, curso e rede, por UF/município | Censo 2023 e 2024 (suplemento técnico) |
| C4. Oferta EPT (Modelo) | Oferta EPT | Resíduos de um modelo OLS de matrículas (setor econômico, PIB) | 2011–2021 |
| D1. Dinamismo Econômico | Demanda EPT | Índice de dinamismo municipal (crescimento do PIB per capita) | PIB 2002–2021 |
| D2. APLs | Demanda EPT | Especialização ocupacional (Quociente Locacional por CBO 4 díg.) e cursos correspondentes | RAIS 2023–2024 |
| D3. Informalidade | Demanda EPT | Taxa de formalidade por município (RAIS + PNAD-C) | 2023 e 2024 |
| E1. Oferta e Demanda EPT | Conexão | Correspondência cursos CNCT ↔ ocupações CBO gerada por IA, com matrículas e vínculos | Censo e RAIS 2023–2024 |
| E2. Escassez de Profissionais Técnicos | Conexão | Diferença salarial admitidos/desligados, rotatividade, estoque; tipologia de escassez | CAGED/RAIS 2020–2024 |

Cores das abas: Azul = Demografia (A), Laranja = Finanças (B), Verde = Oferta (C),
Verde-lima = Demanda (D), Roxo = Conexão oferta-demanda (E).

### Cenários financeiros (abas B)

| Opção | Abatimento | FEF | Investimento | Juros |
|---|---|---|---|---|
| II-A | 20% | 1% | 1% | 0% |
| II-B | 10% | 1,5% | 1,5% | 0% |
| II-C | — | 2% | 2% | 0% |
| III-A | 20% | 1% | 0% | 1% |
| III-B | 10% | 1,5% | 0,5% | 1% |
| III-C | — | 2% | 1% | 1% |
| IV-A | 10% | 1% | 0% | 2% |
| IV-B | — | 1,5% | 0,5% | 2% |
| ND | Não adere | — | — | 4% |

### Indicadores-chave (como estão no código)

- **Meta 11 (A2/C):** meta = 3 × matrículas EPT de 2013, em três opções de cálculo
  (1: integrado + concomitante + subsequente; 2: integrado + concomitante; 3: só integrado).
- **Dinamismo (D1):** média ponderada do crescimento do PIB per capita, 2002–2011 com peso 1,0 e
  2012–2021 com peso 1,5; apresentado em decis.
- **APLs (D2):** QL ≥ 5 = prioridade alta; 2,5–5 = média; 1,25–2,5 = padrão.
- **Escassez (E2):** percentis da diferença salarial (média móvel de 12 meses), da taxa de
  rotatividade e do estoque líquido → "Alerta de Escassez", "Tendência", "Estável", "Sinal de Excesso".

## Equipe (conforme o relatório final, `latex/LatHex_light/sections/part0/equipe.tex`)

- **Suhas Parandekar** (Banco Mundial): líder do projeto; detém o acesso ao S3 e os dados locais
- **Paulo Nascimento**: demanda por cursos técnicos
- **Gabriel Grabowski**: oferta de EPT
- **Fábio Maciel**: desenvolvimento e análise de dados
- **Marina Bomura**: coordenação e gestão
- FGV-DGPE: Carlos Ávila e Rogério Vidal (simulações financeiras; o cabeçalho de
  `avila_vidal_01a.R` cita "Bruno Vidal"), Garabed Kenchian (dados de EPT/matrículas)

## Outros produtos no repositório

- Relatório final em LaTeX: `latex/LatHex_light/` (`light.tex`, seções em `sections/`)
- Inventário de dados de fev/2026: `latex/2026/` (desatualizado, ver armadilhas no `CLAUDE.md`)
- Apresentações: `produtos/*.pptx` (Ferramenta Analítica, dez/2025; Policy Notes)
- Seminário "Juros por Educação" (maio/2024): `seminarios/`
- Painéis Tableau relacionados (Garabed Kenchian): https://public.tableau.com/app/profile/garabed.kenchian/vizzes
