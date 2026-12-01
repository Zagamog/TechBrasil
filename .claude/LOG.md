# LOG do projeto TechBrasil / PROPAG

Diário de sessões, com a entrada mais recente no topo. Toda sessão, humana ou de agente, inclusive as
exploratórias, ganha uma entrada.

Formato sugerido:

```
## AAAA-MM-DD — <título curto> (<quem / agente>)
**Feito:** ...
**Decisões:** ...
**Arquivos tocados:** ...
**Pendências / próximos passos:** ...
```

---

## 2026-12-01 — Retomada do projeto: levantamento das bases e documentação (sessão com Claude Code)

**Feito:**
- Leitura completa do repositório, do app `RShiny/Produtos2/BM_FGV_Propag2.R` e dos cabeçalhos de
  todos os scripts ativos; rastreamento da linhagem de cada arquivo que o app carrega (40 arquivos).
- Conferência do site publicado no Posit Connect: as 15 abas coincidem com o código do repositório.
  Seletores do site: Censo técnico e informalidade 2023/2024; modelo C4 2011–2021; finanças 2025–2054;
  meta 2030.
- Revisão do histórico do Git: quatro scripts geradores de insumos do app foram apagados em fev/2026
  (`rais_apo4a.R`, `regioes1a.R`/`regioes2a.R`, `divida1b.py`, `cod_cbo1*`). Ver
  `docs/03_bases_de_dados.md`, seção 5.
- Identificação de erros no inventário de fev/2026 (`latex/2026/techbrazil_data_inventory.tex`).
- Criação da documentação para agentes: `.claude/CLAUDE.md`, `.claude/docs/01_projeto.md`,
  `02_estrutura_pastas.md`, `03_bases_de_dados.md` e este LOG.

**Decisões:**
- O AWS S3 (`techbrazildata`) deixa de ser usado. Os dados vão para uma pasta compartilhada no
  OneDrive, mantendo a estrutura `rawdata/` → `working/`. O Git continua sendo o repositório de código.
- Suhas Parandekar (membro do projeto) tem o acesso ao S3 e os arquivos que só existiam localmente.
  É por ele que passa a cópia para o OneDrive.

**Arquivos tocados:** apenas os novos arquivos em `.claude/`. Nenhum script ou dado foi alterado.

**Pendências / próximos passos:**
1. Suhas copiar para o OneDrive: o bucket S3 inteiro, os arquivos locais de `D:/Country/Brazil/TechBrazil/`
   (RAIS, cubes, índices APL, PNAD, `.pkl` da IA) e os 40 arquivos do app publicado.
2. Dar acesso de colaborador no Posit Connect a quem for publicar.
3. Recuperar do Git os quatro scripts apagados e colocá-los de volta no pipeline.
4. Substituir a sincronização S3 (`aws.s3` + `.env`) e os caminhos `D:/` por um caminho
   configurável para a pasta do OneDrive.
5. Verificar as novas safras disponíveis (Censo 2025, RAIS 2025, CAGED 2025–26, PIB municipal
   após 2021, PNAD 2025) e mapear os pontos do app com anos fixos no código.
6. Decidir se `latex/2026/techbrazil_data_inventory.tex` será corrigido ou substituído por estes docs.
