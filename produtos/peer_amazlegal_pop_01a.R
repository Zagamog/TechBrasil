###############################################################################
# peer_amazlegal_pop_01a.R
#
# PROPAG / Belém ECD — Peer city + Amazônia Legal município lists
#
# OBJETIVO:
#   From IBGE 2025 population estimates, build two filtered lists of
#   municípios:
#     1. Peer cities by population: 0.5× to 1.5× Belém's 2025 population
#     2. Amazônia Legal: all municípios in the 9 AL UFs
#
#   Output is one master tibble with all 5,571 municípios plus boolean
#   flags `is_peer_belem` and `is_amazonia_legal`, saved as .rda.
#
# AMAZÔNIA LEGAL DEFINITION (using all 9 UFs — standard econometric usage):
#   AC, AM, AP, MA, MT, PA, RO, RR, TO
#   This is broader than the strict legal definition (which cuts MA west of
#   meridian 44°W and MT north of parallel 13°S) but is the conventional
#   working definition.
#
# INSUMOS:
#   D:/Country/Brazil/TechBrazil/rawdata/ibge/POP2025_20251031.xls
#
# SAÍDAS:
#   working/ibge/municipios_pop2025.rda            (master file, 5,571 rows)
#   working/ibge/municipios_pop2025.csv            (same, CSV format)
#   working/lookup/municipios_peer_belem.rda       (peer subset only)
#   working/lookup/municipios_amazonia_legal.rda   (AL subset only)
###############################################################################

library(dplyr)
library(readxl)

###############################################################################
# CONFIG
###############################################################################

XLS_PATH    <- "D:/Country/Brazil/TechBrazil/rawdata/ibge/POP2025_20251031.xls"
WORK_DIR    <- "working/ibge"
LOOKUP_DIR  <- "working/lookup"
dir.create(WORK_DIR,   showWarnings = FALSE, recursive = TRUE)
dir.create(LOOKUP_DIR, showWarnings = FALSE, recursive = TRUE)

# Belém município IBGE code: 1501402 → 6-dig: 150140
CO_MUN6_BELEM <- 150140

# Population band (multipliers of Belém's pop)
PEER_LOW_MULT  <- 0.3
PEER_HIGH_MULT <- 1.5

# Amazônia Legal UFs (full state, conventional definition)
AMAZ_LEGAL_UF_CODES <- c("11",   # RO
                         "12",   # AC
                         "13",   # AM
                         "14",   # RR
                         "15",   # PA
                         "16",   # AP
                         "17",   # TO
                         "21",   # MA
                         "51")   # MT

###############################################################################
# READ AND PARSE XLS
###############################################################################

if (!file.exists(XLS_PATH)) {
  stop("Arquivo não encontrado: ", XLS_PATH,
       "\nAjuste XLS_PATH no topo do script.")
}

# Inspect sheet names first
sheet_names <- excel_sheets(XLS_PATH)
message(">> Sheets disponíveis no XLS: ", paste(sheet_names, collapse = ", "))

# Read the "Municípios" sheet — first 5 columns only (column F has phantom
# formatting). Header is on row 2; data starts row 3. Footnote rows after
# row 5573 are filtered out downstream via the SG_UF validity check.
pop_raw <- read_excel(XLS_PATH,
                      sheet = "Municípios",
                      range = cell_cols("A:E"),
                      skip = 1,
                      col_types = c("text", "text", "text", "text", "text"))

# Column names from IBGE XLS:
#   COD. UF       = 2-digit UF code (CO_UF)
#   COD. MUNIC    = 5-digit muni code suffix (NOT the full IBGE code!)
# We construct:
#   CO_MUN  = paste0(CO_UF, suffix) = 7-digit full IBGE code with check digit
#   CO_MUN6 = first 6 of CO_MUN              = drops the check digit
# (matching df_codes_ibge convention used elsewhere in the pipeline)
names(pop_raw) <- c("SG_UF", "CO_UF", "CO_MUN_SUFFIX", "NM_MUN", "POP_2025")

message(">> Rows lidas: ", nrow(pop_raw))

###############################################################################
# CLEAN
###############################################################################

# IBGE files often have footer notes appended; filter to rows with valid UF.
pop <- pop_raw %>%
  filter(!is.na(SG_UF), nchar(SG_UF) == 2,
         !is.na(POP_2025)) %>%
  mutate(
    # Population: strip parenthetical superscript notes like "517,709 (1)"
    POP_2025 = gsub("\\([0-9]+\\)", "", POP_2025),
    POP_2025 = gsub("[\\.,\\s]", "", POP_2025, perl = TRUE),
    POP_2025 = as.numeric(POP_2025),
    # Build 7-digit CO_MUN: CO_UF (2) + CO_MUN_SUFFIX (5) = 7 digits incl. DV
    CO_MUN  = paste0(CO_UF, CO_MUN_SUFFIX),
    # 6-digit form drops the check digit (DV) — matches RAIS join key
    CO_MUN6 = as.integer(substr(CO_MUN, 1, 6)),
    CO_MUN  = as.integer(CO_MUN)
  ) %>%
  filter(!is.na(POP_2025), !is.na(CO_MUN6))

message(">> Municípios após limpeza: ", format(nrow(pop), big.mark = ","))
message(">> População total Brasil: ",
        format(sum(pop$POP_2025), big.mark = ","))

###############################################################################
# IDENTIFY BELÉM AND BUILD PEER BAND
###############################################################################

belem_row <- pop %>% filter(CO_MUN6 == CO_MUN6_BELEM)
if (nrow(belem_row) != 1) {
  stop("Belém não encontrado em CO_MUN6 == ", CO_MUN6_BELEM,
       " (achados: ", nrow(belem_row), ")")
}
pop_belem <- belem_row$POP_2025

peer_low  <- pop_belem * PEER_LOW_MULT
peer_high <- pop_belem * PEER_HIGH_MULT

message("\n=== Belém anchor ===")
message(sprintf(">> Belém 2025: %s habitantes",
                format(pop_belem, big.mark = ",")))
message(sprintf(">> Peer band: %s to %s (%.1fx to %.1fx Belém)",
                format(round(peer_low),  big.mark = ","),
                format(round(peer_high), big.mark = ","),
                PEER_LOW_MULT, PEER_HIGH_MULT))

###############################################################################
# ADD FLAGS
###############################################################################

pop_flagged <- pop %>%
  mutate(
    is_peer_belem       = POP_2025 >= peer_low & POP_2025 <= peer_high,
    is_amazonia_legal   = CO_UF %in% AMAZ_LEGAL_UF_CODES,
    is_belem            = CO_MUN6 == CO_MUN6_BELEM,
    pop_ratio_to_belem  = POP_2025 / pop_belem
  ) %>%
  select(CO_MUN6, CO_UF, CO_MUN, NM_MUN, SG_UF, POP_2025,
         pop_ratio_to_belem, is_peer_belem, is_amazonia_legal, is_belem)

###############################################################################
# SUMMARY
###############################################################################

n_peer    <- sum(pop_flagged$is_peer_belem)
n_amaz    <- sum(pop_flagged$is_amazonia_legal)
n_overlap <- sum(pop_flagged$is_peer_belem & pop_flagged$is_amazonia_legal)

message("\n=== Counts ===")
message(sprintf(">> Total municípios:                  %s",
                format(nrow(pop_flagged), big.mark = ",")))
message(sprintf(">> Peer cities (incl. Belém):         %d",  n_peer))
message(sprintf(">> Amazônia Legal:                    %d",  n_amaz))
message(sprintf(">> Peer cities IN Amazônia Legal:     %d",  n_overlap))

# Show peer cities sorted by population (largest first)
message("\n=== Peer cities by 2025 population ===")
peer_table <- pop_flagged %>%
  filter(is_peer_belem) %>%
  arrange(desc(POP_2025)) %>%
  select(CO_MUN6, NM_MUN, SG_UF, POP_2025, pop_ratio_to_belem, is_amazonia_legal)

print(peer_table, n = Inf)

###############################################################################
# SAVE
###############################################################################

# Master file with all municípios + flags
municipios_pop2025 <- pop_flagged
save(municipios_pop2025,
     file = file.path(WORK_DIR, "municipios_pop2025.rda"))
write.csv(municipios_pop2025,
          file = file.path(WORK_DIR, "municipios_pop2025.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# Peer subset only (convenience)
municipios_peer_belem <- pop_flagged %>% filter(is_peer_belem)
save(municipios_peer_belem,
     file = file.path(LOOKUP_DIR, "municipios_peer_belem.rda"))

# Amazônia Legal subset only
municipios_amazonia_legal <- pop_flagged %>% filter(is_amazonia_legal)
save(municipios_amazonia_legal,
     file = file.path(LOOKUP_DIR, "municipios_amazonia_legal.rda"))

message("\n>> Salvo:")
message("   ", file.path(WORK_DIR,   "municipios_pop2025.rda"),
        " (master, ", nrow(municipios_pop2025), " rows)")
message("   ", file.path(WORK_DIR,   "municipios_pop2025.csv"))
message("   ", file.path(LOOKUP_DIR, "municipios_peer_belem.rda"),
        " (", nrow(municipios_peer_belem), " rows)")
message("   ", file.path(LOOKUP_DIR, "municipios_amazonia_legal.rda"),
        " (", nrow(municipios_amazonia_legal), " rows)")

df_temp <- municipios_pop2025 %>% filter(is_peer_belem & is_amazonia_legal)

