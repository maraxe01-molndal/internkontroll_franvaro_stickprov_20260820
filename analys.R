library(tidyverse)
library(odbc)
library(molndalSKF)
library(writexl)


# Uppgift var att slumpa ut två elever per enhet baserat på de som hade genomsnittlig frånvaro under period 25/26 mellan 15% och 50%


con <- anslut_databas("analys_db")
con_procapita <- anslut_databas("procapita")


franvaro_raw <- DBI::dbGetQuery(con, "select * from clean.franvaro")
placeringar_raw <- DBI::dbGetQuery(con, "select * from placeringar")
namn_raw <- DBI::dbGetQuery(con_procapita, "select * from [SKF_KJ1].[SKF_KJ1].KJ1P0PER")

namn <- namn_raw %>% 
  select(PERSONNR, NAMN)

franvaro <- franvaro_raw %>% 
  filter(termin == "VT26") %>% 
  group_by(personnummer, enhet_namn) %>% 
  summarize(
    total_lektionstid = sum(lektion_langd, na.rm = TRUE),
    total_franvarotid = sum(franvaro_tid, na.rm = TRUE),
    andel_franvaro = if_else(total_lektionstid != 0, total_franvarotid / total_lektionstid, 0) * 100,
    .groups = "drop"
  ) %>% 
  filter(between(andel_franvaro, 30, 50)) %>% 
  group_by(enhet_namn) %>% 
  slice_sample(n = 2) %>% 
  left_join(namn, by = join_by(personnummer == PERSONNR)) %>% 
  drop_na(enhet_namn)

# Skriv till fil
write_xlsx(franvaro, "slumpade_elever.xlsx")


# Hur många per skola har frånvaro i intervallet?

franvaro_per_enhet <- franvaro_raw %>% 
  filter(termin == "VT26") %>% 
  group_by(personnummer, enhet_namn) %>% 
  summarize(
    total_lektionstid = sum(lektion_langd, na.rm = TRUE),
    total_franvarotid = sum(franvaro_tid, na.rm = TRUE),
    andel_franvaro = if_else(
      total_lektionstid != 0,
      total_franvarotid / total_lektionstid,
      0
    ) * 100,
    .groups = "drop"
  ) %>% 
  filter(between(andel_franvaro, 30, 50)) %>% 
  count(enhet_namn, name = "antal_elever") %>% 
  arrange(desc(antal_elever))

franvaro_per_enhet
