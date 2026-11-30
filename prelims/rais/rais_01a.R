###############################################################################
# rais_01a.R
#
# PROPAG / Juros por Educação — Preparação de Dados
# Extração de Microdados RAIS (Vínculos) por Ano
#
# USO NAS ABAS: D2 (APLs), D3 (Informalidade), E1 (Oferta-Demanda),
#               Belém ECD (perfil de trabalhadoras-mães)
#               Via rais_02a.R, rais_02b.R, e rais_apo_*.R
#
# OBJETIVO:
#   Ler os arquivos regionais de microdados RAIS (formato .txt),
#   selecionar 9 colunas essenciais para o pipeline,
#   combinar todas as regiões, juntar com códigos geográficos IBGE,
#   e salvar um arquivo .rda por ano.
#
#   O script processa um ano por vez para gerenciamento de memória
#   (~57-92 milhões de vínculos por ano, ~10-25 GB em .txt).
#
# ═══════════════════════════════════════════════════════════════════════
# ORIGEM DOS DADOS BRUTOS
# ═══════════════════════════════════════════════════════════════════════
#
#   Os microdados RAIS são disponibilizados pelo MTE via FTP anônimo:
#     ftp://ftp.mtps.gov.br/pdet/microdados/RAIS/{ANO}/
#
#   PROCEDIMENTO DE DOWNLOAD (manual, em Windows):
#     1. Abrir WinSCP → Nova Conexão:
#        Protocolo: FTP
#        Host: ftp.mtps.gov.br
#        Usuário: anonymous
#        Senha: (em branco)
#     2. Navegar até /pdet/microdados/RAIS/{ANO}/
#     3. Baixar os arquivos RAIS_VINC_PUB_*.7z para:
#        rawdata/rais/mintraemp_download/raw_7z_files/{ANO}/
#
#   PROCEDIMENTO DE EXTRAÇÃO (manual, em Windows corporativo WB):
#
#     ESTRATÉGIAS QUE FALHARAM em máquinas WB (Banco Mundial):
#       - 7za.exe standalone: bloqueado por Device Guard / AppLocker
#       - 7-Zip via Explorer (botão direito → 7-Zip → Extrair):
#         bloqueado em algumas configurações WB mesmo com 7-Zip
#         instalado via instalador oficial
#
#     ESTRATÉGIA QUE FUNCIONOU (testada 2025/2026 em laptop WB Lenovo):
#       1. Instalar WinRAR (via WB IT se necessário)
#       2. No Explorer: botão direito no .7z → menu WinRAR →
#          "Extract Here" ou "Extract to {pasta}\"
#       3. Destino: rawdata/rais/mintraemp_download/txt_extracted/{ANO}/
#
#     IMPORTANTE — EXTENSÃO .COMT:
#       Arquivos extraídos via WinRAR saem com extensão .COMT em vez
#       de .txt (provavelmente devido a metadados internos do .7z).
#       O script aceita .COMT nativamente (ver list.files pattern
#       abaixo), mas para consistência recomenda-se renomear para .txt:
#         - No Explorer: selecionar todos, F2 (rename), aceitar
#         - Ou via PowerShell:
#             Get-ChildItem *.COMT |
#               Rename-Item -NewName {$_.Name -replace '\.COMT$','.txt'}
#
# ═══════════════════════════════════════════════════════════════════════
# TAMANHO DOS ARQUIVOS (não viáveis para S3)
# ═══════════════════════════════════════════════════════════════════════
#
#   2025: ~24 GB, ~91,7 milhões vínculos, 27 UFs, 5.571 municípios
#   2024: ~57,8 milhões vínculos ativos
#   2023: ~55,3 milhões vínculos ativos
#
# ═══════════════════════════════════════════════════════════════════════
# FORMATO DOS ARQUIVOS
# ═══════════════════════════════════════════════════════════════════════
#
#   Encoding: Latin-1
#
#   2023 (sep = ";"): 59 colunas, nomes curtos
#   2024 (sep = ","): 61 colunas, nomes com sufixo " - Código"
#   2025 (sep = ","): 62 colunas, adiciona "Categoria Trabalhador - Código"
#
#   Posições típicas das colunas selecionadas (formato 2024+):
#
#   [ 8] CBO 2002 Ocupação - Código          *** SELECIONADA → CodCBO
#   [12] Ind Vínculo Ativo 31/12 - Código    *** SELECIONADA → vinculos
#   [18] Escolaridade Após 2005 - Código     *** SELECIONADA → escolaridade
#   [20] Idade                                *** SELECIONADA → idade
#   [26] Município - Código                   *** SELECIONADA → CO_MUN6
#   [31] Raça Cor - Código                    *** SELECIONADA → raca_cor
#   [35] Vl Rem Média Nom                    *** SELECIONADA → remuneracao
#   [37] CNAE 2.0 Subclasse - Codigo          *** SELECIONADA → cnae_subclasse
#   [38] Sexo - Código                        *** SELECIONADA → sexo
#
#   NOTA: CNAE 2.0 Subclasse (7 dígitos) é o nível mais granular publicado.
#   Pode-se derivar Classe (5 dígitos) pelos primeiros 5 caracteres.
#   RAIS também tem CNAE 2.0 Classe na coluna 9 — selecionamos a Subclasse
#   por ser superset e máxima flexibilidade downstream.
#
#   NOTA: Em 2025 a coluna está rotulada como "Subclasse - Codigo" (sem
#   acento agudo em "Código"). O grep pattern "CNAE 2.0 Subclasse" cobre
#   ambas as grafias por ignorar o sufixo.
#
# COLUNAS SELECIONADAS (9 de ~61-62):
#
#   CodCBO          — Código CBO 2002 (6 dígitos, identifica ocupação)
#   vinculos        — Vínculo ativo em 31/12 (1=ativo, 0=inativo)
#   escolaridade    — Escolaridade após 2005 (código 1-11, -1):
#                       1=Analfabeto ... 7=Médio completo ... 9=Superior completo
#                       10=Mestrado, 11=Doutorado, -1=Não identificado
#   idade           — Idade do trabalhador
#   CO_MUN6         — Código do município do estabelecimento (6 dígitos IBGE)
#   raca_cor        — Raça/Cor (código IBGE):
#                       1=Indígena, 2=Branca, 4=Preta, 6=Amarela,
#                       8=Parda, 9=Não identificado, -1=Ignorado
#                     IMPORTANTE: códigos 9 e -1 representam tipicamente
#                     2-15% (caindo). Manter no microdado, filtrar downstream.
#   remuneracao     — Remuneração média nominal (R$)
#   cnae_subclasse  — CNAE 2.0 Subclasse (7 dígitos, atividade do estabelecimento):
#                     ex: "8610101" = Atividades de atendimento hospitalar
#                     Para análises setoriais agregadas, mapear via
#                     crosswalk CNAE → setor (Saúde, Agronegócio, etc.)
#                     Pode-se derivar Classe (5 dígitos) via substr(,1,5).
#   sexo            — Sexo (1=Masculino, 2=Feminino)
#
# SAÍDA (local — arquivos grandes, não vão ao S3):
#   working/rais/{ANO}/rais{ANO}.rda
#
# DEPENDÊNCIAS: data.table, dplyr
# NÃO USA S3 — script 100% local
###############################################################################

library(data.table)
library(dplyr)

###############################################################################
# CONFIGURAÇÃO — AJUSTAR CONFORME AMBIENTE LOCAL
###############################################################################

# NOTA: O diretório de trabalho deve ser a raiz do projeto
#   setwd("D:/Country/Brazil/TechBrazil")  # ou equivalente

# Diretório base dos arquivos RAIS extraídos
RAIS_BASE <- "rawdata/rais/mintraemp_download"

# Anos a processar
ANOS <- c(2023, 2024, 2025)

# Nomes padronizados para o pipeline (saída) — 9 colunas
NOMES_PADRAO <- c(
  "CodCBO",
  "vinculos",
  "escolaridade",
  "idade",
  "CO_MUN6",
  "raca_cor",
  "remuneracao",
  "cnae_subclasse",
  "sexo"
)

# Padrões grep para encontrar as 9 colunas desejadas
# (robustos às diferenças de nomenclatura entre anos)
#
# Formato 2023 (sep=";"): nomes curtos sem sufixo
# Formato 2024+ (sep=","): nomes com sufixo " - Código" (ou " - Codigo" sem acento)
#
PADROES_COLUNAS <- list(
  CodCBO         = "CBO.*Ocupa.*2002|CBO 2002.*Ocupa",
  vinculos       = "V.nculo Ativo 31.12",
  escolaridade   = "Escolaridade",
  idade          = "^Idade$",
  CO_MUN6        = "^Munic.pio( - C.digo)?$",
  raca_cor       = "Ra.a.+Cor",
  remuneracao    = "Rem.*M.dia Nom",
  cnae_subclasse = "CNAE 2.0 Subclasse",
  sexo           = "^Sexo"
)

# Função para detectar separador automaticamente
detectar_separador <- function(arquivo) {
  con <- file(arquivo, "rb")
  linha1 <- readLines(con, n = 1, warn = FALSE)
  close(con)
  n_virgulas <- nchar(gsub("[^,]", "", linha1, useBytes = TRUE), type = "bytes")
  n_pontovirgula <- nchar(gsub("[^;]", "", linha1, useBytes = TRUE), type = "bytes")
  if (n_pontovirgula > n_virgulas) return(";")
  return(",")
}

# Função para encontrar coluna por padrão grep
encontrar_coluna <- function(nomes, padrao, nome_saida) {
  idx <- grep(padrao, nomes, ignore.case = TRUE, perl = TRUE)
  if (length(idx) == 0) return(NA_integer_)
  if (length(idx) > 1) {
    nomes_match <- nomes[idx]
    sem_trab <- idx[!grepl("Trab", nomes_match, ignore.case = TRUE)]
    if (length(sem_trab) >= 1) idx <- sem_trab[1]
    else idx <- idx[1]
    message("   ", nome_saida, " → [", idx, "] ", nomes[idx], " (de ", length(idx), " matches)")
  } else {
    message("   ", nome_saida, " → [", idx, "] ", nomes[idx])
  }
  return(idx)
}

###############################################################################
# PROCESSAMENTO
###############################################################################

# Carregar códigos geográficos IBGE
load("working/ibge/df_codes_ibge.rda")
df_geo <- df_codes_ibge %>%
  select(CO_MUN6, NM_MUN, SG_UF, CO_UF, NM_UF) %>%
  distinct()

for (ano in ANOS) {
  
  message("\n", strrep("=", 60))
  message("=== PROCESSANDO RAIS ", ano, " ===")
  message(strrep("=", 60))
  
  saida_dir <- file.path("working/rais", as.character(ano))
  saida_arquivo <- file.path(saida_dir, paste0("rais", ano, ".rda"))
  
  if (file.exists(saida_arquivo)) {
    message(">> Saída já existe: ", saida_arquivo)
    message(">> Para reprocessar, remova o arquivo e execute novamente")
    next
  }
  
  txt_dir <- file.path(RAIS_BASE, "txt_extracted", as.character(ano))
  lista_arquivos <- list.files(txt_dir, pattern = "\\.(txt|COMT)$",
                               full.names = TRUE, ignore.case = TRUE)
  
  if (length(lista_arquivos) == 0) {
    message(">> ERRO: Nenhum arquivo .txt ou .COMT encontrado em: ", txt_dir)
    message(">> Verifique se os .7z foram extraídos corretamente (ver preâmbulo)")
    next
  }
  
  message(">> Arquivos encontrados: ", length(lista_arquivos))
  for (f in lista_arquivos) {
    message("   ", basename(f), " (",
            format(file.size(f) / 1e6, big.mark = ".", decimal.mark = ",",
                   nsmall = 0), " MB)")
  }
  
  # Auto-detectar separador e colunas usando arquivo NI ou primeiro disponível
  arquivo_teste <- list.files(txt_dir, pattern = "NI\\.(txt|COMT)$",
                              full.names = TRUE, ignore.case = TRUE)
  if (length(arquivo_teste) == 0) arquivo_teste <- lista_arquivos[1]
  else arquivo_teste <- arquivo_teste[1]
  
  sep_ref <- detectar_separador(arquivo_teste)
  message(">> Separador de referência (NI): '", sep_ref, "'")
  
  nomes_ref <- names(fread(arquivo_teste, nrows = 0, sep = sep_ref,
                           encoding = "Latin-1"))
  message(">> Colunas no arquivo de referência: ", length(nomes_ref))
  
  message(">> Mapeando colunas:")
  indices_ref <- sapply(names(PADROES_COLUNAS), function(nome) {
    encontrar_coluna(nomes_ref, PADROES_COLUNAS[[nome]], nome)
  })
  
  faltantes <- names(indices_ref)[is.na(indices_ref)]
  if (length(faltantes) > 0) {
    message(">> ERRO: Colunas não encontradas: ", paste(faltantes, collapse = ", "))
    message(">> Colunas disponíveis:\n",
            paste(sprintf("   [%2d] %s",
                          seq_along(nomes_ref), nomes_ref),
                  collapse = "\n"))
    next
  }
  message(">> Todas as 9 colunas encontradas")
  
  lista_dt <- list()
  
  for (arquivo in lista_arquivos) {
    nome_base <- basename(arquivo)
    tamanho_mb <- file.size(arquivo) / 1e6
    
    if (tamanho_mb < 1) {
      message(">> Pulando ", nome_base, " (< 1 MB)")
      next
    }
    
    message(">> Lendo: ", nome_base, " (",
            format(tamanho_mb, big.mark = ".", decimal.mark = ",",
                   nsmall = 0), " MB)")
    
    sep_arq <- detectar_separador(arquivo)
    if (sep_arq != sep_ref) {
      message("   AVISO: separador diferente da referência: '", sep_arq, "'")
      nomes_arq <- names(fread(arquivo, nrows = 0, sep = sep_arq,
                               encoding = "Latin-1"))
      indices_arq <- sapply(names(PADROES_COLUNAS), function(nome) {
        encontrar_coluna(nomes_arq, PADROES_COLUNAS[[nome]], nome)
      })
      if (any(is.na(indices_arq))) {
        message("   ERRO: Colunas não encontradas em ", nome_base, " — pulando")
        next
      }
    } else {
      indices_arq <- indices_ref
    }
    
    dt <- fread(arquivo, sep = sep_arq, encoding = "Latin-1",
                showProgress = TRUE, select = as.integer(indices_arq),
                quote = "")
    
    setnames(dt, NOMES_PADRAO)
    
    message("   ", format(nrow(dt), big.mark = "."), " vínculos")
    lista_dt <- c(lista_dt, list(dt))
  }
  
  message("\n>> Combinando ", length(lista_dt), " regiões...")
  dt_all <- rbindlist(lista_dt, use.names = TRUE)
  rm(lista_dt)
  gc()
  
  message(">> Total bruto: ", format(nrow(dt_all), big.mark = "."),
          " vínculos")
  
  # Converter tipos
  dt_all[, CodCBO := as.character(CodCBO)]
  dt_all[, CO_MUN6 := as.integer(CO_MUN6)]
  dt_all[, raca_cor := as.integer(raca_cor)]
  dt_all[, cnae_subclasse := as.character(cnae_subclasse)]
  
  # Filtrar município inválido (999999 = não identificado)
  n_invalidos <- sum(dt_all$CO_MUN6 == 999999, na.rm = TRUE)
  n_na <- sum(is.na(dt_all$CO_MUN6))
  dt_all <- dt_all[CO_MUN6 != 999999 & !is.na(CO_MUN6)]
  message(">> Removidos: ", format(n_invalidos, big.mark = "."),
          " com CO_MUN6=999999, ", format(n_na, big.mark = "."), " NAs")
  
  # Join com códigos geográficos
  message(">> Juntando com códigos geográficos IBGE...")
  rais_ano <- merge(dt_all, df_geo, by = "CO_MUN6", all.x = TRUE)
  rm(dt_all)
  gc()
  
  # Validação
  n_total <- nrow(rais_ano)
  n_ativos <- sum(rais_ano$vinculos == 1, na.rm = TRUE)
  n_ufs <- length(unique(rais_ano$SG_UF[!is.na(rais_ano$SG_UF)]))
  n_muns <- length(unique(rais_ano$CO_MUN6))
  
  # Distribuição de raça/cor
  raca_dist <- table(rais_ano$raca_cor, useNA = "ifany")
  raca_labels <- c("1" = "Indígena", "2" = "Branca", "4" = "Preta",
                   "6" = "Amarela", "8" = "Parda", "9" = "Não ident.",
                   "-1" = "Ignorado")
  
  # Diagnóstico CNAE
  n_cnae_unique <- n_distinct(rais_ano$cnae_subclasse)
  n_cnae_na <- sum(is.na(rais_ano$cnae_subclasse) |
                     rais_ano$cnae_subclasse == "" |
                     rais_ano$cnae_subclasse == "{ñ class}")
  
  message("\n>> Validação RAIS ", ano, ":")
  message(">> Total: ", format(n_total, big.mark = "."), " vínculos")
  message(">> Vínculos ativos (31/12): ", format(n_ativos, big.mark = "."))
  message(">> UFs: ", n_ufs, " | Municípios: ", format(n_muns, big.mark = "."))
  message(">> CNAE subclasses distintas: ", n_cnae_unique,
          " | sem CNAE válido: ", format(n_cnae_na, big.mark = "."))
  message(">> Distribuição raça/cor:")
  for (cod in names(raca_dist)) {
    label <- if (cod %in% names(raca_labels)) raca_labels[[cod]] else "?"
    pct <- round(raca_dist[[cod]] / n_total * 100, 1)
    message("     [", cod, " ", label, "]: ",
            format(raca_dist[[cod]], big.mark = "."), " (", pct, "%)")
  }
  
  # Salvar
  dir.create(saida_dir, recursive = TRUE, showWarnings = FALSE)
  nome_obj <- paste0("rais", ano)
  assign(nome_obj, rais_ano)
  save(list = nome_obj, file = saida_arquivo)
  message(">> Salvo: ", saida_arquivo)
  
  # Limpar memória
  rm(rais_ano)
  rm(list = nome_obj)
  gc()
}

message("\n=== rais_01a.R concluído ===")