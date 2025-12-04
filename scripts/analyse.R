# ============================================
# KOMPLETTER CODE: Excel → PERMANOVA
# ============================================

# --- 1. PAKETE INSTALLIEREN & LADEN ---
install.packages("readxl")
install.packages("vegan")
install.packages("dplyr")

library(readxl)
library(vegan)
library(dplyr)

# --- 2. DATEN EINLESEN ---
daten <- read_excel("data/data_Fragebogenselbststaendigkeit_2025-12-03_19-49.xlsx")

# --- 3. DATEN VORBEREITEN & UMCODIEREN ---
daten_clean <- daten %>%
  select(S113_01:S113_14, subjective_social_status, DD08, DD12) %>%
  mutate(
    # Subjective Social Status: 1-5 = Gruppe 1, 6-10 = Gruppe 2
    sss_gruppe = ifelse(subjective_social_status <= 5, 1, 2),
    # Geschlecht: nur männlich (1) und weiblich (2) behalten
    geschlecht = ifelse(DD08 %in% c(1, 2), DD08, NA)
  ) %>%
  filter(!is.na(geschlecht)) %>%
  na.omit()

# Prüfen: Wie viele Fälle sind übrig?
print(paste("Anzahl Fälle:", nrow(daten_clean)))

# --- 4. S113-MATRIX ERSTELLEN (numerisch) ---
s113_matrix <- daten_clean %>% 
  select(S113_01:S113_14) %>%
  mutate(across(everything(), as.numeric))

# --- 5. DISTANZMATRIX BERECHNEN ---
dist_matrix <- vegdist(s113_matrix, method = "euclidean")

# ============================================
# BETADISPER (VARIANZHOMOGENITÄT PRÜFEN)
# ============================================

beta1 <- betadisper(dist_matrix, as.factor(daten_clean$sss_gruppe))
print("=== BETADISPER: Social Status ===")
print(anova(beta1))

beta2 <- betadisper(dist_matrix, as.factor(daten_clean$geschlecht))
print("=== BETADISPER: Geschlecht ===")
print(anova(beta2))

beta3 <- betadisper(dist_matrix, as.factor(daten_clean$DD12))
print("=== BETADISPER: Studienabschluss Eltern ===")
print(anova(beta3))

# ============================================
# PERMANOVA (GRUPPENVERGLEICHE)
# ============================================

perm1 <- adonis2(s113_matrix ~ sss_gruppe, data = daten_clean, method = "euclidean")
print("=== PERMANOVA: Social Status ===")
print(perm1)

perm2 <- adonis2(s113_matrix ~ geschlecht, data = daten_clean, method = "euclidean")
print("=== PERMANOVA: Geschlecht ===")
print(perm2)

perm3 <- adonis2(s113_matrix ~ DD12, data = daten_clean, method = "euclidean")
print("=== PERMANOVA: Studienabschluss Eltern ===")
print(perm3)

print("=== FERTIG! ===")
