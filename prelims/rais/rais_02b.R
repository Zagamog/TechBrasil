###############################################################################
# rais_02b.R
#

# AS OF May 15, 2026 did not run this code as I switched from CBO to CNAE
# The crosswalk on 5 sectors is QBQ_CNCT based
# PROPAG / Juros por Educação — Preparação de Dados
# Agregação RAIS por CBO × UF × DEMOGRÁFICOS (sexo, faixa_etaria, raca_cor)
#
# USO NAS ABAS: D2 (APLs com recorte demográfico), D3 (Informalidade por
#               demográficos), E1 (Oferta-Demanda por demográficos),
#               five_sectors_analysis (emprego por sexo/idade/raça)
#
# OBJETIVO:
#   Variante paralela de rais_02a.R que mantém três dimensões demográficas
#   como dimensões adicionais de agregação. Produz seis arquivos (três
#   anos × dois níveis CBO):
#     - CBO 6 dígitos × UF × DEMOG → rais_cbo6_uf_demog{YY}.rda
#     - CBO 4 dígitos × UF × DEMOG → rais_cbo4_uf_demog{YY}.rda
#   Ambos enriquecidos com a hierarquia completa da CBO 2002.
#
#   ESTRATÉGIA DE ENRIQUECIMENTO CBO:
#     Idêntica a rais_02a.R — hierarquia construída dos CSVs oficiais
#     do MTE (cobertura ~2.700 CBOs), com nomes de ocupação do QBQ
#     (1.899 CBOs) como camada adicional.
#
#   DIMENSÕES DEMOGRÁFICAS:
#
#     sexo (código RAIS, mantido como integer):
#       1 = Masculino
#       2 = Feminino
#       Vínculos com sexo inválido (não 1 nem 2) são removidos antes
#       da agregação, com mensagem diagnóstica.
#
#     faixa_etaria (derivada de idade, ordered factor com 7 brackets):
#       "10-17"   — adolescente
#       "18-24"   — jovem
#       "25-34"   — adulto jovem (pico reprodutivo no Brasil)
#       "35-44"   — adulto (cauda reprodutiva + filhos pequenos em casa)
#       "45-54"   — adulto maduro
#       "55-64"   — pré-aposentadoria
#       "65+"     — idoso
#       Vínculos com idade < 10 ou > 100 ou NA são removidos antes da
#       agregação, com mensagem diagnóstica.
#
#     raca_cor (código IBGE, mantido como integer):
#       1 = Indígena
#       2 = Branca
#       4 = Preta
#       6 = Amarela (asiático-descendente)
#       8 = Parda
#       9 = Não identificado
#      -1 = Ignorado
#       TODOS os códigos são mantidos (inclusive 9 e -1). Downstream
#       decide se filtrar ou agregar conforme análise. Para análises
#       de equidade racial Negros = código 4 (Preta) + código 8 (Parda).
#
# HISTÓRICO DE PROCESSAMENTO:
#   2023, 2024, 2025: processados neste run (dados definitivos)
#   Pré-requisito: rais_01a.R rodado com 8 colunas (incluindo raca_cor).
#
# RELAÇÃO COM rais_02a.R:
#   rais_02a.R produz aggregados sem dimensões demográficas (vinculos
#   colapsados sobre sexo/idade/raca_cor).
#   rais_02b.R produz aggregados com as três dimensões demográficas
#   (uma linha por CBO × UF × sexo × faixa_etaria × raca_cor).
#   Ambos coexistem; downstream scripts escolhem qual consumir.
#
# INSUMOS:
#   LOCAL (de rais_01a.R — arquivos grandes, não no S3):
#     working/rais/2023/rais2023.rda   (8 colunas, incluindo raca_cor)
#     working/rais/2024/rais2024.rda   (8 colunas, incluindo raca_cor)
#     working/rais/2025/rais2025.rda   (8 colunas, incluindo raca_cor)
#
#   S3 (de qbq_03a.R):
#     working/qbq/qbq_ocup_cmento1.rda
#
#   S3 (CSVs estáticos do MTE):
#     rawdata/cbo/CBO2002 - Grande Grupo.csv
#     rawdata/cbo/CBO2002 - SubGrupo Principal.csv
#     rawdata/cbo/CBO2002 - SubGrupo.csv
#     rawdata/cbo/CBO2002 - Familia.csv
#     rawdata/cbo/CBO2002 - Ocupacao.csv
#
# SAÍDAS (S3 e local) — uma por ano em ANOS:
#   working/rais/rais_cbo6_uf_demog{YY}.rda  — CBO 6 dígitos × UF × DEMOG
#   working/rais/rais_cbo4_uf_demog{YY}.rda  — CBO 4 dígitos × UF × DEMOG
#   Onde {YY} ∈ {23, 24, 25}
#
# VARIÁVEIS NAS SAÍDAS:
#   rais_cbo6_uf_demog{YY}:
#     CodCBO, sexo, faixa_etaria, raca_cor, vinculos,
#     CO_UF, SG_UF, NM_UF,
#     cbo_1dig, cbo_gragru, cbo_2dig, cbo_prigru,
#     cbo_4dig, cbo_familia, Ocupação
#
#   rais_cbo4_uf_demog{YY}:
#     sexo, faixa_etaria, raca_cor, vinculos,
#     CO_UF, SG_UF, NM_UF,
#     cbo_1dig, cbo_gragru, cbo_2dig, cbo_prigru,
#     cbo_4dig, cbo_familia
#
# DEPENDÊNCIAS: dplyr, readr, janitor, stringr, aws.s3, dotenv
# NOTA: Requer rais_01a.R (versão 8-colunas) executado localmente antes.
###############################################################################

library(dplyr)
library(readr)
library(janitor)
library(stringr)
library(aws.s3)
library(dotenv)

###############################################################################
# CONFIGURAÇÃO
###############################################################################

dotenv::load_dot_env()
S3_BUCKET <- "techbrazildata"

# NOTA: O diretório de trabalho deve ser a raiz do projeto
#   setwd("D:/Country/Brazil/TechBrazil")  # ou equivalente

# Anos a processar
ANOS <- c(2023, 2024, 2025)

# Sufixos curtos para nomes de arquivo (23, 24, 25)
SUFIXOS <- c("23", "24", "25")

# Brackets de faixa etária (7 brackets)
# Limites: c(10, 18, 25, 35, 45, 55, 65, 101) com right=FALSE
# Resulta em: [10,18), [18,25), [25,35), [35,45), [45,55), [55,65), [65,101)
FAIXA_BREAKS <- c(10, 18, 25, 35, 45, 55, 65, 101)
FAIXA_LABELS <- c("10-17", "18-24", "25-34", "35-44", "45-54", "55-64", "65+")

# Insumos S3
S3_QBQ_CMENTO <- "working/qbq/qbq_ocup_cmento1.rda"
S3_CBO_BASE   <- "rawdata/cbo/"
CBO_CSVS <- c(
  "CBO2002 - Grande Grupo.csv",
  "CBO2002 - SubGrupo Principal.csv",
  "CBO2002 - SubGrupo.csv",
  "CBO2002 - Familia.csv",
  "CBO2002 - Ocupacao.csv"
)

###############################################################################
# FUNÇÕES DE SINCRONIZAÇÃO S3
###############################################################################

sincronizar_s3 <- function(caminho_local, s3_key, bucket) {
  dir.create(dirname(caminho_local), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(caminho_local)) {
    message(">> Baixando do S3: ", s3_key)
    tryCatch({
      save_object(object = s3_key, bucket = bucket, file = caminho_local)
      message("   Download concluído.")
    }, error = function(e) stop("Erro ao baixar do S3: ", e$message))
  } else {
    message(">> Versão local encontrada: ", caminho_local)
  }
}

conteudo_identico_s3 <- function(caminho_local, s3_key, bucket) {
  tryCatch({
    md5_local <- tools::md5sum(caminho_local)
    info <- suppressMessages(head_object(object = s3_key, bucket = bucket))
    etag_s3 <- gsub('"', '', attr(info, "etag"))
    return(unname(md5_local) == etag_s3)
  }, error = function(e) return(FALSE))
}

upload_s3_se_diferente <- function(caminho_local, s3_key, bucket) {
  identico <- tryCatch(
    conteudo_identico_s3(caminho_local, s3_key, bucket),
    error = function(e) FALSE
  )
  if (isTRUE(identico)) {
    message(">> Upload dispensado (idêntico): ", s3_key)
    return(invisible(FALSE))
  }
  tryCatch({
    put_object(file = caminho_local, object = s3_key, bucket = bucket)
    message(">> Upload ao S3 concluído: ", s3_key)
    return(invisible(TRUE))
  }, error = function(e) {
    message(">> Erro no upload: ", e$message)
    return(invisible(FALSE))
  })
}

rda_valido <- function(caminho) {
  if (!file.exists(caminho)) return(FALSE)
  tryCatch({
    load(caminho, envir = new.env())
    TRUE
  }, error = function(e) {
    message(">> Arquivo corrompido: ", caminho)
    file.remove(caminho)
    FALSE
  })
}

###############################################################################
# PASSO 0: CONSTRUIR HIERARQUIA CBO 2002
###############################################################################

message("=== PASSO 0: Hierarquia CBO 2002 ===")

# Sincronizar CSVs do S3
dir.create("rawdata/cbo", recursive = TRUE, showWarnings = FALSE)
for (csv_nome in CBO_CSVS) {
  sincronizar_s3(file.path("rawdata/cbo", csv_nome),
                 paste0(S3_CBO_BASE, csv_nome), S3_BUCKET)
}

cbo_base <- "rawdata/cbo/"

# Grande Grupo (1 dígito)
df_gg <- read_delim(paste0(cbo_base, "CBO2002 - Grande Grupo.csv"),
                    delim = ";", locale = locale(encoding = "LATIN1"),
                    show_col_types = FALSE) %>%
  clean_names() %>%
  rename(cbo_1dig = codigo, cbo_gragru = titulo) %>%
  mutate(cbo_1dig = str_pad(as.character(cbo_1dig), 1, pad = "0"))

# CORREÇÃO MANUAL: GG 8 (processos contínuos) — ver qbq_03a.R
df_gg$cbo_gragru[df_gg$cbo_1dig == "8"] <-
  "TRABALHADORES DA PRODUÇÃO DE BENS E SERVIÇOS INDUSTRIAIS CONTINUOS"

# Subgrupo Principal (2 dígitos)
df_sgp <- read_delim(paste0(cbo_base, "CBO2002 - SubGrupo Principal.csv"),
                     delim = ";", locale = locale(encoding = "LATIN1"),
                     show_col_types = FALSE) %>%
  clean_names() %>%
  rename(cbo_2dig = codigo, cbo_prigru = titulo) %>%
  mutate(cbo_2dig = str_pad(as.character(cbo_2dig), 2, pad = "0"))

# Subgrupo (3 dígitos)
df_sg <- read_delim(paste0(cbo_base, "CBO2002 - SubGrupo.csv"),
                    delim = ";", locale = locale(encoding = "LATIN1"),
                    show_col_types = FALSE) %>%
  clean_names() %>%
  rename(cbo_3dig = codigo, cbo_subgru = titulo) %>%
  mutate(cbo_3dig = str_pad(as.character(cbo_3dig), 3, pad = "0"))

# Família Ocupacional (4 dígitos)
df_fam <- read_delim(paste0(cbo_base, "CBO2002 - Familia.csv"),
                     delim = ";", locale = locale(encoding = "LATIN1"),
                     show_col_types = FALSE) %>%
  clean_names() %>%
  rename(cbo_4dig = codigo, cbo_familia = titulo) %>%
  mutate(cbo_4dig = str_pad(as.character(cbo_4dig), 4, pad = "0"))

# Ocupação (6 dígitos)
df_ocup <- read_delim(paste0(cbo_base, "CBO2002 - Ocupacao.csv"),
                      delim = ";", locale = locale(encoding = "LATIN1"),
                      show_col_types = FALSE) %>%
  clean_names() %>%
  rename(cbo_6dig = codigo, cbo_nome = titulo) %>%
  mutate(
    cbo_1dig = str_sub(cbo_6dig, 1, 1),
    cbo_2dig = str_sub(cbo_6dig, 1, 2),
    cbo_3dig = str_sub(cbo_6dig, 1, 3),
    cbo_4dig = str_sub(cbo_6dig, 1, 4)
  )

# CORREÇÃO MANUAL: duplicata — ver qbq_03a.R
df_ocup$cbo_nome[df_ocup$cbo_nome == "Operador de pá carregadeira" &
                   df_ocup$cbo_3dig == "715"] <- "Operador de pá carregadeira715"

# Hierarquia completa
df_cbo_hier <- df_ocup %>%
  left_join(df_fam, by = "cbo_4dig") %>%
  left_join(df_sg,  by = "cbo_3dig") %>%
  left_join(df_sgp, by = "cbo_2dig") %>%
  left_join(df_gg,  by = "cbo_1dig") %>%
  relocate(cbo_6dig, cbo_nome, cbo_4dig, cbo_familia, cbo_3dig, cbo_subgru,
           cbo_2dig, cbo_prigru, cbo_1dig, cbo_gragru)

message(">> Hierarquia CBO: ", nrow(df_cbo_hier), " ocupações (6 dígitos)")
message(">> Famílias (4 dígitos): ", n_distinct(df_cbo_hier$cbo_4dig))

# Lookup para 6 dígitos: hierarquia completa
lookup_cbo6 <- df_cbo_hier %>%
  select(cbo_6dig, cbo_nome, cbo_4dig, cbo_familia,
         cbo_3dig, cbo_subgru, cbo_2dig, cbo_prigru,
         cbo_1dig, cbo_gragru) %>%
  distinct()

# Lookup para 4 dígitos: hierarquia sem ocupação individual
lookup_cbo4 <- df_cbo_hier %>%
  select(cbo_4dig, cbo_familia, cbo_3dig, cbo_subgru,
         cbo_2dig, cbo_prigru, cbo_1dig, cbo_gragru) %>%
  distinct()

###############################################################################
# PASSO 0B: CARREGAR NOMES DE OCUPAÇÃO DO QBQ (OPCIONAL)
###############################################################################

message("=== PASSO 0B: Nomes de ocupação QBQ ===")

local_cmento <- "working/qbq/qbq_ocup_cmento1.rda"
sincronizar_s3(local_cmento, S3_QBQ_CMENTO, S3_BUCKET)
load(local_cmento)  # → qbq_ocup_cmento1

lookup_ocup_qbq <- qbq_ocup_cmento1 %>%
  select(CodCBO, Ocupação) %>%
  distinct()

message(">> Nomes QBQ disponíveis para ", nrow(lookup_ocup_qbq), " CBOs")

###############################################################################
# PROCESSAMENTO POR ANO
###############################################################################

for (i in seq_along(ANOS)) {
  
  ano <- ANOS[i]
  suf <- SUFIXOS[i]
  
  message("\n", strrep("=", 60))
  message("=== RAIS ", ano, " — Agregação CBO × UF × DEMOG ===")
  message(strrep("=", 60))
  
  # Nomes dos arquivos de saída
  nome_cbo6 <- paste0("rais_cbo6_uf_demog", suf)
  nome_cbo4 <- paste0("rais_cbo4_uf_demog", suf)
  local_cbo6 <- file.path("working/rais", paste0(nome_cbo6, ".rda"))
  local_cbo4 <- file.path("working/rais", paste0(nome_cbo4, ".rda"))
  s3_cbo6 <- paste0("working/rais/", nome_cbo6, ".rda")
  s3_cbo4 <- paste0("working/rais/", nome_cbo4, ".rda")
  
  # Verificar se ambas as saídas já existem
  if (rda_valido(local_cbo6) && rda_valido(local_cbo4)) {
    message(">> Saídas já existem para ", ano, " — verificando S3")
    
    upload_s3_se_diferente(local_cbo6, s3_cbo6, S3_BUCKET)
    upload_s3_se_diferente(local_cbo4, s3_cbo4, S3_BUCKET)
    
    load(local_cbo6)
    load(local_cbo4)
    
  } else {
    
    ###########################################################################
    # CARREGAR RAIS DO ANO
    ###########################################################################
    
    rais_arquivo <- file.path("working/rais",
                              as.character(ano), paste0("rais", ano, ".rda"))
    
    if (!file.exists(rais_arquivo)) {
      message(">> ERRO: Arquivo não encontrado: ", rais_arquivo)
      message(">> Execute rais_01a.R primeiro")
      next
    }
    
    message(">> Carregando: ", rais_arquivo)
    load(rais_arquivo)  # → rais{ano}
    rais_raw <- get(paste0("rais", ano))
    rm(list = paste0("rais", ano))
    
    message(">> Vínculos carregados: ", format(nrow(rais_raw), big.mark = "."))
    
    # Verificar pré-requisito: coluna raca_cor deve existir
    if (!"raca_cor" %in% names(rais_raw)) {
      message(">> ERRO: coluna raca_cor não encontrada em ", rais_arquivo)
      message(">> Rerodar rais_01a.R (versão 8-colunas) antes de rais_02b.R")
      next
    }
    
    # Filtrar vínculos sem geografia válida (CO_MUN6 que não casou com IBGE)
    n_sem_geo <- sum(is.na(rais_raw$SG_UF))
    if (n_sem_geo > 0) {
      rais_raw <- rais_raw[!is.na(rais_raw$SG_UF), ]
      message(">> Removidos ", format(n_sem_geo, big.mark = "."),
              " vínculos sem UF (CO_MUN6 não encontrado no IBGE)")
    }
    
    # Filtrar sexo inválido (manter apenas 1=Masculino, 2=Feminino)
    n_sexo_invalido <- sum(!(rais_raw$sexo %in% c(1, 2)))
    if (n_sexo_invalido > 0) {
      rais_raw <- rais_raw[rais_raw$sexo %in% c(1, 2), ]
      message(">> Removidos ", format(n_sexo_invalido, big.mark = "."),
              " vínculos com sexo inválido (não 1 nem 2)")
    }
    
    # Filtrar idade inválida (< 10, > 100, ou NA)
    n_idade_invalida <- sum(is.na(rais_raw$idade) |
                            rais_raw$idade < 10 |
                            rais_raw$idade > 100)
    if (n_idade_invalida > 0) {
      rais_raw <- rais_raw[!is.na(rais_raw$idade) &
                           rais_raw$idade >= 10 &
                           rais_raw$idade <= 100, ]
      message(">> Removidos ", format(n_idade_invalida, big.mark = "."),
              " vínculos com idade inválida (NA, <10 ou >100)")
    }
    
    # Derivar faixa_etaria como ordered factor
    rais_raw$faixa_etaria <- cut(rais_raw$idade,
                                 breaks = FAIXA_BREAKS,
                                 labels = FAIXA_LABELS,
                                 right = FALSE,
                                 ordered_result = TRUE,
                                 include.lowest = FALSE)
    
    # Diagnóstico: distribuição de faixa_etaria
    faixa_dist <- table(rais_raw$faixa_etaria)
    message(">> Distribuição faixa_etaria:")
    for (fx in names(faixa_dist)) {
      pct <- round(faixa_dist[[fx]] / nrow(rais_raw) * 100, 1)
      message("     ", fx, ": ", format(faixa_dist[[fx]], big.mark = "."),
              " (", pct, "%)")
    }
    
    ###########################################################################
    # PASSO 1: AGREGAÇÃO CBO 6 DÍGITOS × UF × DEMOG
    ###########################################################################
    
    message("=== PASSO 1: CBO 6 dígitos × UF × DEMOG ===")
    
    rais_cbo6 <- rais_raw %>%
      filter(!is.na(CodCBO) & CodCBO != "") %>%
      mutate(CodCBO = as.character(CodCBO)) %>%
      group_by(CodCBO, sexo, faixa_etaria, raca_cor,
               CO_UF, SG_UF, NM_UF) %>%
      summarise(vinculos = sum(vinculos, na.rm = TRUE), .groups = "drop") %>%
      arrange(CO_UF, sexo, faixa_etaria, raca_cor, desc(vinculos))
    
    message(">> Agregação bruta: ", format(nrow(rais_cbo6), big.mark = "."),
            " combinações CBO6 × UF × DEMOG")
    message(">> Total vínculos: ", format(sum(rais_cbo6$vinculos), big.mark = "."))
    
    # Juntar hierarquia CBO
    rais_cbo6 <- rais_cbo6 %>%
      left_join(lookup_cbo6, by = c("CodCBO" = "cbo_6dig")) %>%
      left_join(lookup_ocup_qbq, by = "CodCBO") %>%
      mutate(Ocupação = coalesce(Ocupação, cbo_nome)) %>%
      select(CodCBO, sexo, faixa_etaria, raca_cor, vinculos,
             CO_UF, SG_UF, NM_UF,
             cbo_1dig, cbo_gragru, cbo_2dig, cbo_prigru,
             cbo_4dig, cbo_familia, Ocupação)
    
    # Diagnóstico de cobertura
    n_sem_hier <- sum(is.na(rais_cbo6$cbo_gragru))
    n_sem_nome <- sum(is.na(rais_cbo6$Ocupação))
    message(">> Sem hierarquia CBO: ", n_sem_hier, " linhas (",
            n_distinct(rais_cbo6$CodCBO[is.na(rais_cbo6$cbo_gragru)]),
            " CBOs distintos)")
    message(">> Sem nome de ocupação: ", n_sem_nome, " linhas")
    
    # Preencher cbo_1dig, cbo_2dig, cbo_4dig a partir do CodCBO quando possível
    rais_cbo6 <- rais_cbo6 %>%
      mutate(
        cbo_1dig = if_else(is.na(cbo_1dig), substr(CodCBO, 1, 1), cbo_1dig),
        cbo_2dig = if_else(is.na(cbo_2dig), substr(CodCBO, 1, 2), cbo_2dig),
        cbo_4dig = if_else(is.na(cbo_4dig), substr(CodCBO, 1, 4), cbo_4dig)
      )
    
    # Salvar
    assign(nome_cbo6, rais_cbo6)
    save(list = nome_cbo6, file = local_cbo6)
    message(">> Salvo: ", local_cbo6)
    upload_s3_se_diferente(local_cbo6, s3_cbo6, S3_BUCKET)
    
    ###########################################################################
    # PASSO 2: AGREGAÇÃO CBO 4 DÍGITOS × UF × DEMOG
    ###########################################################################
    
    message("=== PASSO 2: CBO 4 dígitos × UF × DEMOG ===")
    
    rais_cbo4 <- rais_raw %>%
      filter(!is.na(CodCBO) & CodCBO != "") %>%
      mutate(cbo_4dig = substr(as.character(CodCBO), 1, 4)) %>%
      group_by(cbo_4dig, sexo, faixa_etaria, raca_cor,
               CO_UF, SG_UF, NM_UF) %>%
      summarise(vinculos = sum(vinculos, na.rm = TRUE), .groups = "drop") %>%
      arrange(CO_UF, sexo, faixa_etaria, raca_cor, desc(vinculos))
    
    message(">> Agregação bruta: ", format(nrow(rais_cbo4), big.mark = "."),
            " combinações CBO4 × UF × DEMOG")
    message(">> Total vínculos: ", format(sum(rais_cbo4$vinculos), big.mark = "."))
    
    # Juntar hierarquia CBO 4 dígitos
    rais_cbo4 <- rais_cbo4 %>%
      left_join(lookup_cbo4, by = "cbo_4dig") %>%
      select(sexo, faixa_etaria, raca_cor, vinculos,
             CO_UF, SG_UF, NM_UF,
             cbo_1dig, cbo_gragru, cbo_2dig, cbo_prigru,
             cbo_4dig, cbo_familia)
    
    # Preencher níveis superiores quando ausentes
    rais_cbo4 <- rais_cbo4 %>%
      mutate(
        cbo_1dig = if_else(is.na(cbo_1dig), substr(cbo_4dig, 1, 1), cbo_1dig),
        cbo_2dig = if_else(is.na(cbo_2dig), substr(cbo_4dig, 1, 2), cbo_2dig)
      )
    
    # Diagnóstico
    n_sem_familia <- sum(is.na(rais_cbo4$cbo_familia))
    message(">> Sem cbo_familia: ", n_sem_familia, " linhas")
    
    # Salvar
    assign(nome_cbo4, rais_cbo4)
    save(list = nome_cbo4, file = local_cbo4)
    message(">> Salvo: ", local_cbo4)
    upload_s3_se_diferente(local_cbo4, s3_cbo4, S3_BUCKET)
    
    # Limpar memória
    rm(rais_raw, rais_cbo6, rais_cbo4)
    gc()
    
  } # Fim do bloco else (reprocessamento)
  
  #############################################################################
  # VALIDAÇÃO
  #############################################################################
  
  obj_cbo6 <- get(nome_cbo6)
  obj_cbo4 <- get(nome_cbo4)
  
  # Marginal: sexo
  n_masc <- sum(obj_cbo6$vinculos[obj_cbo6$sexo == 1])
  n_fem  <- sum(obj_cbo6$vinculos[obj_cbo6$sexo == 2])
  
  # Labels para raça/cor
  raca_labels <- c("1" = "Indígena", "2" = "Branca", "4" = "Preta",
                   "6" = "Amarela", "8" = "Parda", "9" = "Não ident.",
                   "-1" = "Ignorado")
  
  message("\n>> Validação RAIS ", ano, ":")
  message(">> ", nome_cbo6, ": ", format(nrow(obj_cbo6), big.mark = "."),
          " linhas | vínculos: ", format(sum(obj_cbo6$vinculos), big.mark = "."))
  message(">> ", nome_cbo4, ": ", format(nrow(obj_cbo4), big.mark = "."),
          " linhas | vínculos: ", format(sum(obj_cbo4$vinculos), big.mark = "."))
  message(">> UFs: ", n_distinct(obj_cbo6$SG_UF))
  message(">> CBOs 6-dig: ", n_distinct(obj_cbo6$CodCBO),
          " | Famílias 4-dig: ", n_distinct(obj_cbo4$cbo_4dig))
  
  # Distribuição marginal: sexo
  total_mf <- n_masc + n_fem
  message(">> Marginal SEXO:")
  message("     Masculino (1): ", format(n_masc, big.mark = "."),
          " (", round(n_masc / total_mf * 100, 1), "%)")
  message("     Feminino  (2): ", format(n_fem, big.mark = "."),
          " (", round(n_fem / total_mf * 100, 1), "%)")
  
  # Distribuição marginal: faixa_etaria
  message(">> Marginal FAIXA_ETARIA:")
  faixa_marg <- obj_cbo6 %>%
    group_by(faixa_etaria) %>%
    summarise(v = sum(vinculos), .groups = "drop") %>%
    arrange(faixa_etaria)
  total_faixa <- sum(faixa_marg$v)
  for (j in seq_len(nrow(faixa_marg))) {
    pct <- round(faixa_marg$v[j] / total_faixa * 100, 1)
    message("     ", as.character(faixa_marg$faixa_etaria[j]), ": ",
            format(faixa_marg$v[j], big.mark = "."), " (", pct, "%)")
  }
  
  # Distribuição marginal: raca_cor
  message(">> Marginal RACA_COR:")
  raca_marg <- obj_cbo6 %>%
    group_by(raca_cor) %>%
    summarise(v = sum(vinculos), .groups = "drop") %>%
    arrange(raca_cor)
  total_raca <- sum(raca_marg$v)
  for (j in seq_len(nrow(raca_marg))) {
    cod <- as.character(raca_marg$raca_cor[j])
    label <- if (cod %in% names(raca_labels)) raca_labels[[cod]] else "?"
    pct <- round(raca_marg$v[j] / total_raca * 100, 1)
    message("     [", cod, " ", label, "]: ",
            format(raca_marg$v[j], big.mark = "."), " (", pct, "%)")
  }
  
  # Limpar objetos do ano
  rm(list = c(nome_cbo6, nome_cbo4))
  rm(obj_cbo6, obj_cbo4)
  gc()
}

message("\n=== rais_02b.R concluído ===")
