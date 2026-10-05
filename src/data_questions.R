library(git2rdata)
library(tidyverse)
library(sf)
library(lubridate)
library(n2khab)
library(inbodb)
library(leaflet)
library(readxl)
library(units)
library(lwgeom)

# remotes::install_github("inbo/n2khab",
#                         build_vignettes = TRUE,
#                         upgrade = TRUE)
source("../soortenmeetnetten-analysis/source/functions_smp.r")
con <- connect_inbo_dbase("S0008_00_Meetnetten")

######################################################################

tellers_vuursalamander <- read_vc(file = "meetnetten_users", root = "raw") %>%
  filter(meetnet == "Vuursalamander") %>%
  filter(role == 10) %>%
  select(meetnet, voornaam = first_name, achternaam = last_name, adres, postcode, gemeente, email)

write.csv2(tellers_vuursalamander, "processed/vuursalamander/vrijwilligers_vuursalamander.csv")


###############################################

bezoeken_abv <- read_vc(file = "bezoeken", root = "raw") %>%
  filter(meetnet == "Algemene Broedvogelmonitoring (ABV)") 

locaties_abv <- bezoeken_abv %>%
  group_by(meetnet, jaar, locatie) %>%
  summarise(aantal_bezoeken = n_distinct(visit_id)) %>%
  ungroup()

overzich_bezoeken <- locaties_abv %>%
  mutate(n_bezoeken = ifelse(aantal_bezoeken < 3, aantal_bezoeken, ">= 3")) %>%
  group_by(meetnet, jaar, n_bezoeken) %>%
  summarise(n_locaties = n_distinct(locatie)) %>%
  ungroup()

aantallen_abv_2023 <- aantallen_abv %>%
  filter(year(datum) >= 2023)

overzicht_abv_2023 <- aantallen_abv_2023 %>%
  mutate(jaar = year(datum)) %>%
  group_by(jaar) %>%
  mutate(tot_locaties = n_distinct(locatie),
         tot_sublocaties = n_distinct(sublocatie)) %>%
  ungroup() %>%
  group_by(meetnet, jaar, tot_locaties, tot_sublocaties, soort_nl, soort_wet) %>%
  summarise(aantal = sum(aantal),
            n_locaties = n_distinct(locatie),
            n_sublocaties = n_distinct(sublocatie)) %>%
  ungroup() %>%
  mutate(prop_locaties =  round(n_locaties/tot_locaties * 100, 1) ,
         prop_sublocaties = round(n_sublocaties/tot_sublocaties * 100, 1)) %>%
  filter(!is.na(soort_wet))

write.csv2(locaties_abv, "processed/bezoeken_per_locaties_abv.csv", row.names = FALSE)
write.csv2(overzich_bezoeken, "processed/overzicht_abv.csv", row.names = FALSE)

write.csv2(overzich_bezoeken, "processed/aantallen_abv_2023.csv", row.names = FALSE)

#####################################################


tellers_orig <- read_vc(file = "tellers", root = "raw")

tellers_n_dagen <- tellers_orig %>%
  filter(jaar >= 2018) %>%
  mutate(inbo_contactpersoon = ifelse(meetnet == "Algemene Vlindermonitoring", "Dirk Maes",
                                      ifelse(meetnet == "Algemene Broedvogelmonitoring (ABV)", "Glenn Vermeersch", "Toon Westra"))) %>%
  group_by(naam_teller) %>%
  mutate(contactpersoon  = str_c(unique(inbo_contactpersoon), collapse = "; "),
         meetnetten = str_c(unique(meetnet), collapse = "; ")) %>%
  ungroup() %>%
  group_by(jaar, naam_teller, contactpersoon, meetnetten) %>%
  summarise(dagen = n_distinct(datum)) %>%
  ungroup() %>%
  group_by(naam_teller, contactpersoon, meetnetten) %>%
  summarise(dagen = max(dagen)) %>%
    ungroup()
  
write.csv2(tellers_n_dagen, "processed/vrijwilligers_dagen.csv", row.names = FALSE)

tellers_n_dagen_totaal <- tellers_orig %>%
  filter(jaar >= 2016) %>%
  group_by(jaar) %>%
  summarise(vrijwilligersdagen = n_distinct(datum, naam_teller)) %>%
  ungroup() 

write.csv2(tellers_n_dagen_totaal, "processed/vrijwilligers_dagen_totaal.csv", row.names = FALSE)

##############################################################

militaire_domeinen <- read_sf(dsn = "gis/militaire_domeinen/vleermuizen", layer = "mil_domeinen_vleermuizen") %>%
  select(naam = NAAM)

militaire_domeinen_2 <- militaire_domeinen %>%
  st_transform(31370)

locaties <- read_sf(dsn = "raw/meetnetten_locaties.gpkg", "locaties")

tellers_info <- read_vc(root = "raw", "meetnetten_users")   

locaties_mil_domeinen <- locaties %>%
  st_transform(31370) %>%
  filter(is_active == TRUE) %>%
  filter(locatie_type == "locatie") %>%
  st_join(militaire_domeinen_2) %>%
  filter(!is.na(domein_id)) %>%
  select(meetnet, locatie, domein_id, geclaimd_door) %>%
  st_drop_geometry()

locatie_users_claim <- read_vc(root = "raw", "locatie_users_20240115") %>%
  mutate(type_teller = "hoofdteller")

locatie_users_reserve <- read_vc(root = "raw", "locatie_users_reserve_20240115") %>%
  mutate(type_teller = "reserveteller") %>%
  filter(interested = TRUE)

locatie_users <- bind_rows(locatie_users_claim,
                           locatie_users_reserve) %>%
  left_join(tellers_info, by = c("soortgroep","meetnet", "first_name", "last_name", "email"))
  
locatie_users_mil_domeinen <- locatie_users %>%
  inner_join(locaties_mil_domeinen, by = c("meetnet", "locatie"))

users_mil_domeinen <- locatie_users_mil_domeinen %>%
  group_by(first_name, last_name, email, meetnet, domein_id) %>%
  mutate(locaties = str_c(locatie, " (", type_teller,")", collapse = ", ")) %>%
  ungroup() %>%
  mutate(locaties_meetnet = str_c(meetnet, ": ", locaties)) %>%
  group_by(first_name, last_name, email, postcode, gemeente, adres, domein_id) %>%
  summarise(meetnetten = str_c(unique(meetnet), collapse = ", "),
            locaties = str_c(unique(locaties_meetnet), collapse = "; ")) %>%
  ungroup() %>%
  rename(voornaam = first_name, achternaam = last_name) %>%
  select(domein_id, everything()) %>%
  arrange(domein_id, achternaam)

write.csv2(users_mil_domeinen, "processed/tellers_militaire_domeinen/tellers_militaire_domeinen.csv", row.names = FALSE)
 
locaties_md_vleermuizen <- locaties %>%
  #filter(meetnet == "Vleermuizen - Wintertellingen") %>%
  st_transform(31370) %>%
  filter(is_active) %>%
  filter(locatie_type == "locatie") %>%
  st_join(militaire_domeinen_2) %>%
  filter(!is.na(naam)) %>%
  select(naam_md = naam, meetnet, locatie, eurobats = is_sample) %>%
  st_drop_geometry() %>%
  left_join(select(locatie_users, meetnet, locatie, type_teller, first_name, last_name, email), by = c("meetnet", "locatie"))
  
locaties_md_vleermuizen_wide <- locaties_md_vleermuizen %>%
  mutate(naam = str_c(first_name, last_name, sep = " ")) %>%
  group_by(meetnet, locatie, naam_md, eurobats, type_teller) %>%
  summarise(naam = str_c(naam, collapse = "; "),
            email = str_c(email, collapse = "; ")) %>%
  ungroup() %>%
  pivot_wider(names_from = "type_teller", values_from = c("naam", "email")) %>%
  select(meetnet, naam_md, locatie, eurobats, naam_hoofdteller, email_hoofdteller, naam_reserveteller, email_reserveteller)

write_csv2(locaties_md_vleermuizen, "processed/tellers_militaire_domeinen/tellers_militaire_domeinen.csv", na = "")

##############################################################


locatie_users <- read_vc("raw/locatie_users")
locatie_users_reserve_orig <- read_vc("raw/locatie_users_reserve")
# temp solution
locatie_users_reserve_orig <- read_csv("raw/20260604_locatie_users_reserve.csv")
users <- read_vc("raw/meetnetten_users")
medetellers <- read_vc("raw/medetellers")

locatie_users_gereserveerd <- locatie_users %>%
  filter(locatie != "ES0079_1_2") %>%
  filter(is_active) %>%
  filter(meetnet != "Algemene Vlindermonitoring") %>%
  filter(!meetnet %in% c("Otter", "Hoogveenglanslibel", "Platte schijfhoorn",
                         "Vliegend hert - inhaalslag (afgerond)",
                         "Zeggekorfslak - inhaalslag (afgerond)",
                         "Vroege glazenmaker")) %>%
  mutate(tekst = str_c(meetnet, ": ", locatie)) %>%
  group_by(first_name, last_name, email) %>%
  summarise(
   locaties = str_c(unique(tekst), collapse = "; ")) %>%
  ungroup() %>%
  mutate(type = "gereserveerd")

locatie_users_reserve <- locatie_users_reserve_orig %>%
  filter(is_active) %>%
  filter(interested) %>%
  filter(meetnet != "Algemene Vlindermonitoring") %>%
  filter(!meetnet %in% c("Otter", "Hoogveenglanslibel", "Platte schijfhoorn",
                         "Vliegend hert - inhaalslag (afgerond)",
                         "Zeggekorfslak - inhaalslag (afgerond)",
                         "Vroege glazenmaker")) %>%
  mutate(tekst = str_c(meetnet, ": ", locatie)) %>%
  group_by(first_name, last_name, email) %>%
  summarise(locaties = str_c(unique(tekst), collapse = "; ")) %>%
  ungroup() %>%
  mutate(type = "reserve")

locatie_users_incl_reserve <- locatie_users %>%
  bind_rows(locatie_users_reserve_orig %>%
              filter(interested)) %>%
  filter(is_active) %>%
  filter(meetnet != "Algemene Vlindermonitoring") %>%
  filter(!meetnet %in% c("Otter", "Hoogveenglanslibel", "Platte schijfhoorn",
                         "Vliegend hert - inhaalslag (afgerond)",
                         "Zeggekorfslak - inhaalslag (afgerond)",
                         "Vroege glazenmaker")) %>%
  group_by(first_name, last_name, email, meetnet) %>%
  summarise(locaties = str_c(unique(locatie), collapse = ", ")) %>%
  ungroup() %>%
  mutate(meetnet_locaties = str_c(meetnet, ": ", locaties)) %>%
  group_by(first_name, last_name, email) %>%
  summarise(locaties = str_c(unique(meetnet_locaties), collapse = "; ")) %>%
  ungroup()

users_meetnetten <- locatie_users %>%
  filter(is_active) %>%
  filter(meetnet != "Algemene Vlindermonitoring") %>%
  filter(!meetnet %in% c("Otter", "Hoogveenglanslibel", "Platte schijfhoorn",
                         "Vliegend hert - inhaalslag (afgerond)",
                         "Zeggekorfslak - inhaalslag (afgerond)",
                         "Vroege glazenmaker")) %>%
  bind_rows(
    locatie_users_reserve <- locatie_users_reserve_orig %>%
      filter(is_active) %>%
      filter(interested) %>%
      filter(meetnet != "Algemene Vlindermonitoring") %>%
      filter(!meetnet %in% c("Otter", "Hoogveenglanslibel", "Platte schijfhoorn",
                             "Vliegend hert - inhaalslag (afgerond)",
                             "Zeggekorfslak - inhaalslag (afgerond)",
                             "Vroege glazenmaker"))
    ) %>%
  group_by(first_name, last_name, email) %>%
  arrange(meetnet) %>%
  summarise(meetnet = str_c(unique(meetnet), collapse = "; ")) %>%
  ungroup()

users_distinct <- users %>%
  distinct(first_name, last_name, adres, postcode, gemeente, email)

locatie_users_all <- locatie_users_gereserveerd %>%
  bind_rows(locatie_users_reserve) %>%
  spread(key = type, value = locaties) %>%
  left_join(users_distinct, by = c("first_name", "last_name", "email")) %>%
  left_join(users_meetnetten, by = c("first_name", "last_name", "email")) %>%
  select(Voornaam = first_name, Achternaam = last_name, Email = email, Adres = adres, Postcode = postcode, Gemeente = gemeente, Meetnet = "meetnet", "Locatie gereserveerd" = gereserveerd, "Locatie reserve" = reserve) %>%
  filter(Voornaam != "") %>%
  filter(Email != "")

write_excel_csv2(locatie_users_all, "processed/overzicht_tellers_versie2026-04-14.csv", na = "", )

# geen onderscheid tussen hoofdteller en reserve
locatie_users_all2 <- locatie_users_incl_reserve %>%
  left_join(users_distinct, by = c("first_name", "last_name", "email")) %>%
  select(Voornaam = first_name, Achternaam = last_name, Adres = adres, Postcode = postcode, Plaats = gemeente, Mailadres = email, locaties) %>%
  filter(Voornaam != "") %>%
  filter(Mailadres != "")

write_excel_csv2(locatie_users_all2, "processed/meetnettellers_versie2026-06-04.csv", na = "")

versie_0601 <- read_csv2("processed/meetnettellers_versie2026-06-01.csv")

nieuw <- locatie_users_all2 %>%
  anti_join(versie_0601, by = c("Mailadres", "locaties"))

nieuw_mailadres <- locatie_users_all2 %>%
  anti_join(versie_0601, by = c("Mailadres"))

bezoeken <- read_vc(file = "bezoeken", root = "raw") %>%
  filter(meetnet != "Algemene Vlindermonitoring")

bezoeken_per_hoofdteller <- bezoeken %>%
  mutate(teller = hoofdteller,
         teller_type = "hoofdteller") %>%
  group_by(meetnet, teller, teller_type) %>%
  summarise(n_tellingen_meetnet = n_distinct(visit_id),
            jaar_min_telling = min(jaar),
            jaar_max_telling = max(jaar)) %>%
  ungroup()

bezoeken_per_medeteller <- bezoeken %>%
  select(-hoofdteller) %>%
  left_join(medetellers, by = "visit_id") %>%
  mutate(teller = str_c(first_name, " ", last_name),
         teller_type = "medeteller") %>%
  filter(!is.na(teller)) %>%
  group_by(meetnet, teller, teller_type) %>%
  summarise(n_tellingen_meetnet = n_distinct(visit_id),
            jaar_min_telling = min(jaar),
            jaar_max_telling = max(jaar)) %>%
  ungroup()

bezoeken_per_teller <- bezoeken_per_hoofdteller %>%
  bind_rows(bezoeken_per_medeteller)

overzicht_bezoeken_users <- users %>%
  mutate(teller = str_c(first_name, " ", last_name)) %>%
  left_join(bezoeken_per_teller, by = c("meetnet", "teller")) %>%
  select(teller, email, role, soortgroep, meetnet, teller_type, n_tellingen_meetnet, jaar_min_telling, jaar_max_telling)

write_csv2(overzicht_bezoeken_users, "output/overzicht_tellingen_users.csv", na = "")

bezoeken_tellers <- bezoeken %>%
  mutate(teller = hoofdteller,
         teller_type = "hoofdteller") %>% 
  select(soortgroep, meetnet, protocol, locatie, jaar, datum, visit_id, bezoek_status, hoofdteller) %>%
  left_join(medetellers %>%
              mutate(medeteller = str_c(first_name, " ", last_name)) %>%
              select(visit_id, medeteller),
            by = "visit_id") %>%
  pivot_longer(cols = c(hoofdteller, medeteller), 
               names_to = "teller_type", 
               values_to = "teller_naam") %>%
  filter(!is.na(teller_naam))

bezoeken_tellers_overzicht <- bezoeken_tellers %>%
  filter(jaar >= 2016) %>%
  group_by(jaar) %>%
  summarise(n_tellers = n_distinct(teller_naam),
            n_locaties = n_distinct(locatie, meetnet),
            n_tellingen = n_distinct(visit_id)) %>%
  ungroup()

write_csv2(bezoeken_tellers_overzicht, "output/overzicht_tellingen_2025.csv", na = "")

bezoeken_tellers_meetnet <- bezoeken_tellers %>%
  filter(jaar >= 2016) %>%
  group_by(meetnet, jaar) %>%
  summarise(n_tellers = n_distinct(teller_naam),
            n_locaties = n_distinct(locatie, meetnet),
            n_tellingen = n_distinct(visit_id)) %>%
  ungroup()
  

#############################################################################################################

bezoeken_per_jaar <- read_vc(file = "bezoeken", root = "raw") %>%
  filter(meetnet != "Algemene Vlindermonitoring") %>%
  group_by(jaar) %>%
  summarise(n_tellingen_totaal = n_distinct(visit_id)) %>%
  ungroup()

##############################################

das_overzicht <- read_vc(file = "data_burchten", root = "processed") %>%
  filter(meetnet == "Das") %>%
  mutate(jaar = year(datum)) %>%
  group_by(meetnet, jaar) %>%
  summarise(n_tellingen_totaal = n_distinct(visit_id)) %>%
  ungroup()

write.csv2(das_overzicht, "processed/overzicht_das.csv", row.names = FALSE)


#####################################################

tracks_libellen <- read_sf("raw/tracks.gpkg") %>%
  filter(soortgroep == "libellen")

st_write(tracks_libellen, "processed/tracks_libellen.gpkg", "tracks")

transecten_libellen <- read_sf("raw/meetnetten_locaties.gpkg", "locaties") %>%
  filter(soortgroep == "libellen")

users_libellen <- read_vc("raw/meetnetten_users") %>%
  filter(soortgroep == "libellen") %>%
  mutate(hoofdteller = str_c(first_name, " ", last_name)) %>%
  distinct(hoofdteller, meetnet, email, reference_obs)

visits_libellen <- read_vc("raw/bezoeken") %>%
  filter(soortgroep == "libellen") %>%
  anti_join(tracks_libellen, by = "visit_id") %>%
  left_join(users_libellen, by = c("meetnet", "hoofdteller")) %>%
  filter(meetnet!= "Rivierrombout") %>%
  filter(!is.na(reference_obs) & reference_obs != "") %>%
  select(meetnet, locatie, datum, start_time, end_time, naam_teller = hoofdteller, email, id_wnm_account = reference_obs)

write.csv2(visits_libellen, "output/bezoeken_libellen_id_wnm_account.csv", row.names = FALSE)


########################################################
# Rapport afwijking soortenbesluit

year_rapportage <- 2025

aantallen <- read_vc("raw/aantallen")

locaties_md <- read_csv("raw/20241118_Tellers_MilitaireDomeinen.csv") %>%
  distinct(meetnet, tellocatie) %>%
  rename(locatie = tellocatie)

aantallen_planten_orig <- read_vc("raw/aantallen_planten") 

beschr_floron_code <- aantallen_planten_orig %>%
  distinct(protocol, code, beschrijving_floroncode)

namen <- aantallen_planten_orig %>%
  distinct(meetnet, soort_nl, soort_wet, soortgroep, primaire_soort)

aantallen_migratie <- read_csv2("output/controle_plantendata/plantenmeetnetten_migratie_2025.csv") %>%
  left_join(beschr_floron_code, by = c("code", "protocol")) %>%
  left_join(namen, by = "meetnet")

aantallen_planten <- aantallen_planten_orig %>%
  filter(validatie != -1) %>%
  bind_rows(aantallen_migratie) %>%
  mutate(aantal_min = ifelse(beschrijving_floroncode == "<1 m²", 0,
                             ifelse(beschrijving_floroncode == "1-5 m²", 1,
                                    ifelse(beschrijving_floroncode == ">5-25 m²", 5,
                                           ifelse(beschrijving_floroncode == ">25-50 m²", 25,
                                                  ifelse(beschrijving_floroncode == ">50-500 m²", 50,
                                                         ifelse(beschrijving_floroncode == ">500-5000 m²", 500, aantal_min)))))),
         aantal_max = ifelse(beschrijving_floroncode == "<1 m²", 1,
                             ifelse(beschrijving_floroncode == "1-5 m²", 5,
                                    ifelse(beschrijving_floroncode == ">5-25 m²", 25,
                                           ifelse(beschrijving_floroncode == ">25-50 m²", 50,
                                                  ifelse(beschrijving_floroncode == ">50-500 m²", 500,
                                                         ifelse(beschrijving_floroncode == ">500-5000 m²", 5000, 
                                                                ifelse(beschrijving_floroncode == "> 5000 exx.", 10000, aantal_max))))))),
         aantal = (aantal_max - aantal_min)/2,
         levensstadium = ifelse(protocol == "Vaatplanten - Oppervlakte", "vegetatievlek (m²)",
                                ifelse(protocol == "Vaatplanten - Aantal individuen", "individu", NA)),
         jaar = year(datum))

aantallen_rapportageANB <- aantallen %>%
  bind_rows(aantallen_planten) %>%
  filter(levensstadium != "") %>%
  filter(type_aantal != "max aantal" | is.na(type_aantal)) %>%
  filter(aantal != 999) %>%
  mutate(levensstadium = ifelse(meetnet == "Hazelmuis", "nest", levensstadium)) %>%
  filter(jaar == year_rapportage) %>%
  group_by( meetnet, levensstadium, locatie, visit_id, soort_nl, soort_wet, primaire_soort) %>%
  summarise(aantal_bezoek = sum(aantal,na.rm=TRUE)) %>%
  group_by(meetnet, soort_nl, soort_wet, primaire_soort, levensstadium, locatie) %>%
  summarise(aantal_locatie = sum(aantal_bezoek),
            maxTelling_locatie = max(aantal_bezoek),
            n_bezoeken = n()) %>%
  group_by(meetnet, levensstadium, primaire_soort, soort_nl, soort_wet) %>%
  summarise(aantalGeteldTotaal = round(sum(aantal_locatie,na.rm = TRUE), 0),
            somMaxGeteldPerLocatie = round(sum(maxTelling_locatie, na.rm=TRUE), 0),
            nBezoeken = sum(n_bezoeken) ,
            nLocaties = n())%>%
  ungroup() %>%
  filter(aantalGeteldTotaal > 0) %>%
  mutate(levensstadium = ifelse(levensstadium == "egg", "ei",
                                ifelse(levensstadium == "unknown", "onbekend",
                                       ifelse(levensstadium == "Larva", "larve",
                                              ifelse(levensstadium == "exuvium", "larvehuidje",
                                                     ifelse(levensstadium == "imago (not fully colored)", "imago (niet volledig uitgekleurd)", levensstadium)))))) %>%
  rename( 'Nederlandse naam' = soort_nl, 'wetenschappelijke naam' = soort_wet, specimens = levensstadium) %>%
  mutate(datum = year_rapportage,
         locatie = "Vlaanderen",
         impact = "geen",
         tijdstip = "Onbekend") %>%
  filter(primaire_soort) %>%
  select(meetnet, 'Nederlandse naam', 'wetenschappelijke naam', specimens, aantalGeteldTotaal, datum, impact, locatie, tijdstip, everything()) %>%
  select(-primaire_soort)

aantallen_rapportageMD <- aantallen %>%
  bind_rows(aantallen_planten) %>%
  semi_join(locaties_md, by = c("meetnet", "locatie")) %>%
  filter(levensstadium != "") %>%
  filter(type_aantal != "max aantal" | is.na(type_aantal)) %>%
  filter(aantal != 999) %>%
  mutate(levensstadium = ifelse(meetnet == "Hazelmuis", "nest", levensstadium),
         locatie = ifelse(locatie == "KleinSchietveld", "Klein Schietveld", locatie),
         locatie = ifelse(str_detect(locatie, "Klein Schietveld"), "Klein Schietveld", locatie),
         locatie = ifelse(str_detect(locatie, "Groot Schietveld"), "Groot Schietveld", locatie),
         locatie = ifelse(str_detect(locatie, "Kamp Beverlo"), "Kamp Beverlo", locatie),
         locatie = ifelse(str_detect(locatie, "Tielenkamp"), "Tielenkamp", locatie)) %>%
  filter(jaar == year_rapportage) %>%
  group_by(soortgroep, meetnet, levensstadium, locatie, visit_id, soort_nl, soort_wet, primaire_soort) %>%
  summarise(aantal_bezoek = sum(aantal,na.rm=TRUE)) %>%
  ungroup() %>%
  mutate(doelsoort = ifelse(primaire_soort, "ja", "nee")) %>%
  group_by(locatie, soortgroep, doelsoort, soort_nl, soort_wet) %>%
  summarise(aantal_locatie = sum(aantal_bezoek),
            maxTelling_locatie = max(aantal_bezoek),
            n_bezoeken = n()) %>%
  ungroup() %>%
  rename('Militair domein' = locatie, 'Nederlandse naam' = soort_nl, 'wetenschappelijke naam' = soort_wet) %>%
  mutate(jaar = year_rapportage) %>%
  #filter(primaire_soort) %>%
  select('Militair domein', jaar, soortgroep, 'Nederlandse naam', 'wetenschappelijke naam', doelsoort, aantalGeteldTotaal = aantal_locatie, nBezoeken = n_bezoeken)

write_excel_csv2(aantallen_rapportageANB, "Output/Afwijkingsvergunning_21-202358_rapportage_2026_resultaten_2025_bijlage.csv", na = "")
write_excel_csv2(aantallen_rapportageMD, "Output/meetnetten_militaire_domeinen_2024.csv", na = "")

########################################################
# datavraag Heivlinder en Rugstreeppad

bezoeken <- read_vc("raw/bezoeken")

status_bezoek <- bezoeken %>%
  filter(voor_analyse) %>%
  filter(validatie != -1) %>%
  select(visit_id, bezoek_status) %>%
  unique()

aantallen <- read_vc("raw/aantallen")

locaties <- st_read("raw/meetnetten_locaties.gpkg", "locaties")

transecten <- st_read("raw/meetnetten_locaties.gpkg", "transecten")

heivlinder_aantallen <- aantallen %>%
  inner_join(status_bezoek, by = "visit_id") %>%
  filter(meetnet == "Heivlinder") %>%
  group_by(meetnet, protocol, locatie, sublocatie, visit_id, datum, bezoek_status) %>%
  summarise(aantal = sum(aantal)) %>%
  ungroup()

write_excel_csv2(heivlinder_aantallen, "output/datavraag_heivlinder_rugstreeppad/heivlinder_aantallen_sectie_versie2021-04-12.csv")

heivlinder_aantallen_bezoek <- heivlinder_aantallen %>%
  group_by(meetnet, protocol, locatie, visit_id, datum, bezoek_status) %>%
  summarise(aantal_transect = sum(aantal, na.rm = TRUE)) %>%
  ungroup()

write_excel_csv2(heivlinder_aantallen_bezoek, "output/datavraag_heivlinder_rugstreeppad/heivlinder_aantallen_transect_versie2021-04-12.csv")

locaties_heivlinder <- locaties %>%
  filter(meetnet == "Heivlinder") %>%
  filter(is_active) %>%
  filter(locatie_type == "locatie") %>%
  select(meetnet, locatie, is_sample) 

locaties_heivlinder %>%
  st_write("output/datavraag_heivlinder_rugstreeppad/heivlinder_locaties_versie2021-04-12.shp", driver = "ESRI Shapefile")

transecten_heivlinder <- transecten %>%
  filter(meetnet == "Heivlinder") %>%
  filter(locatie %in% locaties_heivlinder$locatie) %>%
  select(meetnet, locatie, sublocatie, is_sample, is_active) 

transecten_heivlinder %>%
  st_write("output/datavraag_heivlinder_rugstreeppad/heivlinder_transecten_versie2021-04-12.shp", driver = "ESRI Shapefile")

rugstreeppad_aantallen <-  aantallen %>%
  inner_join(status_bezoek, by = "visit_id") %>%
  filter(meetnet == "Rugstreeppad") %>%
  mutate(activiteit = ifelse(activiteit == "calling", "roepend",
                             ifelse(activiteit == "present", "ter plaatse", activiteit)),
         levensstadium = ifelse(levensstadium == "egg", "eisnoer",
                                ifelse(levensstadium == "Larva", "larve",
                                       ifelse(levensstadium == "juvenile (<2cm)", "juveniel (<2cm)",
                                              ifelse(levensstadium == "juvenile (>2cm)", "juveniel (>2cm)", levensstadium))))) %>%
  select(meetnet, protocol, locatie, visit_id, datum, bezoek_status, sample_id, x, y, levensstadium, activiteit, aantal) %>%
  arrange(locatie, datum)

write_excel_csv2(rugstreeppad_aantallen, "output/data_rugstreeppad/rugstreeppad_aantallen_puntlocatie_versie2025-02-25.csv")

rugstreeppad_aantallen_bezoek <-  rugstreeppad_aantallen %>%
  group_by(meetnet, protocol, locatie, visit_id, datum, bezoek_status, levensstadium, activiteit) %>%
  summarise(aantal = sum(aantal)) %>%
  ungroup()

write_excel_csv2(rugstreeppad_aantallen_bezoek, "output/data_rugstreeppad/rugstreeppad_aantallen_bezoek_versie2025-02-25.csv")

locaties_rugstreeppad <- locaties %>%
  filter(meetnet == "Rugstreeppad") %>%
  filter(locatie_type == "locatie") %>%
  select(meetnet, locatie, actieve_locatie = is_active) 

locaties_rugstreeppad %>%
  st_write("output/data_rugstreeppad/rugstreeppad_locaties_versie2025-02-25.shp", driver = "ESRI Shapefile")

########################################

locaties <- read_sf("raw/meetnetten_locaties.gpkg", "locaties")

transecten <- read_sf("raw/meetnetten_locaties.gpkg", "transecten")

transecten_vlinders <- transecten %>%
  st_drop_geometry() %>%
  filter(soortgroep == "dagvlinders") %>%
  group_by(meetnet, locatie) %>%
  summarise(transect = TRUE,
            n_secties = n()) %>%
  ungroup()

locaties_vlinders <- locaties %>%
  st_drop_geometry() %>%
  filter(soortgroep == "dagvlinders") %>%
  filter(locatie_type == "locatie") %>%
  filter(meetnet != "Gentiaanblauwtje") %>%
  filter(is_active) %>%
  mutate(type_locatie = ifelse(is_sample, "meetnetlocatie", "extra locatie")) %>%
  left_join(transecten_vlinders, by = c("meetnet", "locatie")) %>%
  mutate(transect = ifelse(is.na(transect), FALSE, transect)) %>%
  select(soortgroep, meetnet, locatie, type_locatie,  transect, n_secties) %>%
  arrange(meetnet, locatie)

write.csv2(locaties_vlinders, "output/vlindermeetnetten_transecten.csv", row.names = FALSE)

######################################

data_hamster <- read_vc("processed/data_burchten") %>%
  filter(meetnet == "Hamster") %>%
  select(meetnet, protocol, locatie, datum, soort_wet, soort_nl, aantal, zeker, opmerking, x, y) %>%
  arrange(datum)

write_csv2(data_hamster, "output/meetnetten_burchten_hamster_2016_2023.csv")

data_hamster_sf <- data_hamster %>%
  st_as_sf(coords = c("x", "y"), crs = 31370)

st_write(data_hamster_sf, "output/meetnetten_burchten_hamster_2016_2023.shp")

########################################

locaties_boomkikker <- get_locations_smp() %>%
  filter(meetnet == "Boomkikker") %>%
  select(meetnet, locatie, is_active, is_sample) %>% 
  st_transform(31370)

locaties_boomkikker <- locaties_boomkikker %>%
  mutate(x_coord = st_coordinates(locaties_boomkikker)[,1],
         y_coord = st_coordinates(locaties_boomkikker)[,2]) %>%
  st_drop_geometry() 


bezoeken_boomkikker <- get_visits_smp() %>%
  filter(meetnet == "Boomkikker") %>%
  filter(validatie != -1) %>%
  filter(voor_analyse) %>%  
  select(visit_id, bezoek_status)

boomkikker_data <-get_counts_smp() %>%
  filter(meetnet == "Boomkikker") %>%
  filter(primaire_soort) %>%
  inner_join(bezoeken_boomkikker) %>%
  select(meetnet, protocol, locatie, jaar, datum, visit_id, bezoek_status, opmerkingen, soort_nl, geslacht, activiteit, levensstadium, aantal) %>%
  left_join(locaties_boomkikker, by = c("meetnet", "locatie"))



write_csv2(boomkikker_data, "output/meetnetten_boomkikker_2021-10-04.csv")

locaties_boomkikker_active <- locaties_boomkikker %>%
  filter(is_active) %>%
  select(meetnet, locatie)

st_write(locaties_boomkikker_active, "processed/locaties_meetnet_boomkikker", driver = "ESRI Shapefile")

########################################################################

locaties_rugstreeppad <- get_locations_smp() %>%
  filter(meetnet == "Rugstreeppad") %>%
  filter(is_active) %>%
  select(meetnet, locatie)

locaties_rugstreeppad %>%
  st_write("output/locaties_rugstreeppad", "locaties_rugstreeppad", driver = "ESRI Shapefile")

############################################################################

visits <- get_visits_smp() %>%
  filter(meetnet == "Vuursalamander") %>%
  filter(validatie != -1) %>%
  filter(voor_analyse) %>%
  select(visit_id, bezoek_status, start_time, end_time, notes)

aantallen_vuursalamander_buggenhout  <- get_counts_smp() %>%
  filter(meetnet == "Vuursalamander") %>%
  filter(str_detect(locatie, "Buggenhout")) %>%
  inner_join(visits, by = "visit_id") %>%
  select(meetnet, protocol, locatie, jaar, datum, visit_id, startuur_bezoek = start_time, einduur_bezoek = end_time, bezoek_status, x_lambert72 = x, y_lambert72 = y, aantal, levensstadium, opmerking = notes)

unique(aantallen_vuursalamander_buggenhout$locatie)  
  
aantallen_vuursalamander_buggenhout %>%
  write_csv2("output/meetnetten_vuursalamander_buggenhoutbos_2021-12-03.csv")

############################################################################

visits_wintertellingen <- read_vc("raw/bezoeken") %>%
  filter(meetnet == "Vleermuizen - Wintertellingen")

objecten_winter_2021_2022 <- visits_wintertellingen %>%
  filter(datum >= "2021-06-15", datum < "2022-06-15") %>%
  group_by(locatie) %>%
  summarise(n_tellingen = n_distinct(visit_id),
            datum_bezoek = str_c(datum, collapse = "; ")) %>%
  ungroup() %>%
  mutate(geteld_winter_2021_2022 = "ja")

locaties_winter_2021_2022 <- st_read("raw/meetnetten_locaties.gpkg", "locaties") %>%
  filter(meetnet == "Vleermuizen - Wintertellingen") %>%
  filter(locatie_type == "locatie") %>%
  left_join(objecten_winter_2021_2022, by = "locatie") %>%
  mutate(geteld_winter_2021_2022 = ifelse(is.na(geteld_winter_2021_2022), "nee", geteld_winter_2021_2022)) %>%
  select(meetnet, locatie, geteld_winter_2021_2022, datum_bezoek) %>%
  st_transform(31370)

st_write(locaties_winter_2021_2022, "processed/objecten_winter_2021_2022.gpkg")

##########################################

militair_domein_beverlo  <- read_sf("gis/militaire_domeinen/Gewestplan_MilitairDomein.shp", crs = 31370) %>%
  filter(OIDN %in% c(7653, 38325)) %>%
  st_transform(4326) %>%
  select(hoofdcode = HOOFDCODE)

locaties_beverlo <- st_read("raw/meetnetten_locaties.gpkg", "locaties") %>%
  filter(locatie_type == "locatie",
         meetnet_type == "meetnet",
         meetnet != "Algemene Vlindermonitoring") %>%
  filter(is_active) %>%
  mutate(check = sf::st_is_valid(geom),
         geom_type = ifelse(str_detect(geom_text, "POINT"), "point", "polygon")) %>%
  filter(check) %>%
  st_join(militair_domein_beverlo) %>%
  filter(!is.na(hoofdcode)) %>%
  arrange(soortgroep)

militair_domein_beverlo %>%
  leaflet() %>%
  addTiles() %>%
  addPolygons() %>%
  addPolygons(data = filter(locaties_beverlo, geom_type == "polygon"),  color = "yellow", popup = ~str_c(meetnet, " - ", locatie)) %>%
  addPolygons(data = filter(locaties_beverlo, geom_type == "polygon"),  color = "yellow", popup = ~str_c(meetnet, " - ", locatie)) %>%
  addCircleMarkers(data = filter(locaties_beverlo, geom_type == "point"),  color = "red", popup = ~str_c(meetnet, " - ", locatie))

buiten_md <- c("Kiefhoek/Veewei")

locaties_beverlo <- locaties_beverlo %>%
  filter(! locatie %in% buiten_md ) %>%
  select(meetnet, locatie) %>%
  unique() %>%
  arrange(meetnet, locatie)

aantallen_beverlo <- read_vc("raw/aantallen") %>%
  mutate(locatie = str_to_lower(locatie)) %>%
  filter(str_detect(locatie, "beverlo") | 
           (locatie %in% str_to_lower(locaties_beverlo$locatie))) %>%
  group_by(meetnet, protocol, locatie, datum, visit_id, soort_nl, soort_wet, levensstadium) %>%
  summarize(aantal = sum(aantal)) %>%
  ungroup() %>%
  filter(!is.na(soort_nl))

aantallen_beverlo_planten <- read_vc("raw/aantallen_planten") %>%
  mutate(locatie = str_to_lower(locatie)) %>%
  filter(str_detect(locatie, "beverlo") | 
           (locatie %in% str_to_lower(locaties_beverlo$locatie))) %>%
  select(meetnet, protocol, locatie, datum, visit_id, soort_nl, soort_wet, code, beschrijving_floroncode) %>%
  filter(!is.na(soort_nl))

aantallen_beverlo_abv <- read_vc("raw/aantallen_abv") %>%
  mutate(locatie = str_to_lower(locatie)) %>%
  filter(locatie %in% str_to_lower(locaties_beverlo$locatie)) %>%
  group_by(meetnet, protocol, locatie, datum, visit_id, soort_nl, soort_wet) %>%
  summarize(aantal = sum(aantal)) %>%
  ungroup() %>%
  filter(!is.na(soort_nl))

tellingen_beverlo <- aantallen_beverlo %>%
  bind_rows(aantallen_beverlo_abv) %>%
  bind_rows(aantallen_beverlo_planten) %>%
  arrange(meetnet, locatie, datum, soort_nl)

write_csv2(tellingen_beverlo, "processed/tellingen_beverlo.csv") 

st_write(locaties_beverlo, "processed/locaties_beverlo.gpkg")


####

tellers_libellen <- meetnetten_users %>%
  filter(soortgroep == "libellen") %>%
  filter(role == 10) %>%
  group_by(first_name, last_name, email) %>%
  summarise(meetnetten = str_c(unique(meetnet), collapse = "; ")) %>%
  ungroup() %>%
  filter(first_name != "")

write_csv2(tellers_libellen, "output/tellers_libellenmeetnetten.csv")

aantallen_rombout <- get_counts_smp() %>%
  filter(meetnet %in% c("Rivierrombout", "Beekrombout"))

visits_rombout <- get_visits_smp() %>%
  filter(meetnet %in% c("Rivierrombout", "Beekrombout")) %>%
  select(visit_id, bezoek_status, voor_analyse, opmerking)

aantallen_rombout_loc <- aantallen_rombout %>%
  filter(primaire_soort) %>%
  group_by(visit_id) %>%
  mutate(type_telling = ifelse(any(!is.na(x)), "punttelling", "locatietelling")) %>%
  ungroup() %>%
  filter(!(type_telling == "punttelling" & is.na(x))) %>% 
  group_by(meetnet, locatie, datum, visit_id, levensstadium) %>%
  summarise(aantal = sum(aantal),
            n = (n())) %>%
  ungroup() %>%
  left_join(visits_rombout, by = c("visit_id")) %>%
  select(meetnet, locatie, datum, bezoek_status, voor_analyse, levensstadium, aantal, opmerking) %>%
  filter(voor_analyse) 

locaties_rombout <- get_locations_smp() %>%
  filter(meetnet %in% c("Rivierrombout", "Beekrombout")) %>%
  select(meetnet, locatie)

start_transect <- locaties_rombout %>%
  st_startpoint() %>%
  st_as_sf()

end_transect <- locaties_rombout %>%
  st_endpoint() %>%
  st_as_sf()

leaflet(locaties_rombout) %>%
  addTiles() %>%
  addPolylines() %>%
  addCircleMarkers(data = start_transect, color = "yellow") %>%
  addCircleMarkers(data = end_transect, color = "red")

metadata_transect <- locaties_rombout %>%
  st_transform(31370) %>%
  mutate(lengte_m = round(drop_units(st_length(geom)), 1)) %>%
  st_drop_geometry() %>%
  mutate(start_transect_x = st_coordinates(start_transect)[, 1],
         start_transect_y = st_coordinates(start_transect)[, 2],
         end_transect_x = st_coordinates(end_transect)[, 1],
         end_transect_y = st_coordinates(end_transect)[, 2])

aantallen_rombout_loc %>%
  filter(meetnet == "Beekrombout") %>%
  write_csv2("output/aantallen_beekrombout.csv")

aantallen_rombout_loc %>%
  filter(meetnet == "Rivierrombout") %>%
  write_csv2("output/aantallen_rivierrombout.csv")

metadata_transect %>%
  write_csv2("output/metadata_locaties_rombout.csv")

#########################################

aantallen_vleermuizen <- get_counts_smp() %>%
  filter(meetnet %in% "Vleermuizen - Wintertellingen") %>%
  filter(jaar >= 2020) %>%
  filter(primaire_soort) %>%
  group_by(soort_wet) %>%
  summarise(aantal_tot = sum(aantal)) %>%
  ungroup()

######################################

bezoeken <- get_visits_smp() %>%
  filter(jaar >= 2012) %>%
  select(visit_id, bezoek_status, voor_analyse, notes)

check <- bezoeken %>%
  distinct(soortgroep,meetnet, protocol)

aantallen <- get_counts_smp() 
  
aantallen_select <- aantallen %>%
  filter(primaire_soort) %>%
  semi_join(bezoeken, by = "visit_id") %>%
  select(soortgroep, meetnet, locatie, protocol,  datum, visit_id, sublocatie, sample_id, soort_nl, soort_wet, activiteit, geslacht, levensstadium, aantal, x, y)

data_meetneten <- aantallen_select %>%
  arrange(soortgroep, meetnet, datum) %>%
  inner_join(bezoeken, by = "visit_id")

write_csv2(data_meetneten, "output/datavraag_luis/counts_meetnetten.csv")

aantallen_abv <- read_vc("raw/aantallen_abv")

data_meetneten_abv <- aantallen_abv %>%
  arrange(meetnet, datum) %>%
  select(soortgroep, meetnet, locatie, protocol,  datum, visit_id, sublocatie, sample_id, soort_nl, soort_wet,  aantal) %>%
  inner_join(bezoeken, by = "visit_id")

write_csv2(data_meetneten_abv, "output/datavraag_luis/counts_meetnetten_commonbirds.csv")

data_meetneten_wintertellingen <- read_vc("raw/aantallen_wintertellingen") %>%
  filter(primaire_soort) %>%
  arrange(meetnet, datum) %>%
  select(soortgroep, meetnet, locatie, protocol,  datum, visit_id, sublocatie, sample_id, soort_nl, soort_wet,  aantal) %>%
  inner_join(bezoeken, by = "visit_id")

write_csv2(data_meetneten_wintertellingen, "output/datavraag_luis/counts_meetnetten_bats_winterobjects.csv")

data_planten <- read_sf(dsn = "raw/planten_puntlocaties.gpkg") %>%
  st_transform(31370) 

data_planten <- data_planten %>%
  mutate(x = st_coordinates(data_planten)[,1],
         y = st_coordinates(data_planten)[,1],
         soortgroep = "planten",
         soort_nl = meetnet) %>%
  st_drop_geometry() %>%
  arrange(meetnet, datum) %>%
  select(soortgroep, meetnet, locatie, protocol,  datum, visit_id,  soort_nl, soort_wet = soort_w,  schaal, code, beschrijving_floroncode, x, y, notes = opm) 

write_csv2(data_planten, "output/datavraag_luis/counts_meetnetten_plants.csv")

data_gentiaanblauwtje <- read_vc("raw/aantallen_gentiaanblauwtje") %>%
  filter(primaire_soort) %>%
  mutate(plant = as.numeric(plant),
         stengel = as.numeric(stengel),
         knop = as.numeric(knop)) %>%
  arrange(meetnet, datum, locatie, plant, stengel, knop) %>%
  select(soortgroep, meetnet, locatie, protocol,  datum, visit_id, sample_id, soort_nl, soort_wet, plant, stengel, knop, levensstadium,  aantal) %>%
  inner_join(bezoeken, by = "visit_id")

write_csv2(data_gentiaanblauwtje, "output/datavraag_luis/counts_meetnetten_alconblue.csv")

locaties <- read_sf(dsn = "raw/meetnetten_locaties.gpkg", layer = "locaties") %>%
  filter(meetnet != "Algemene Vlindermonitoring") %>%
  select(soortgroep, meetnet, locatie, is_sample, is_active)

sublocaties <- read_sf(dsn = "raw/meetnetten_locaties.gpkg", layer = "transecten") %>%
  filter(meetnet != "Algemene Vlindermonitoring") %>%
  select(soortgroep, meetnet, locatie, sublocatie)

st_write(locaties, "output/datavraag_luis/meetnetten_locations.gpkg", "main_locations", driver = "GPKG")
st_write(sublocaties, "output/datavraag_luis/meetnetten_locations.gpkg", "sublocations", driver = "GPKG")

##################################################

locaties_libellen <- get_locations_smp(species_group = "libellen") %>%
  filter(meetnet %in% c("Speerwaterjuffer", "Maanwaterjuffer","Kempense heidelibel", "Sierlijke witsnuitlibel", "Gevlekte witsnuitlibel")) %>%
  filter(is_active) %>%
  arrange(meetnet, locatie) %>%
  select(meetnet, locatie)

locaties_libellen %>%
  st_transform(31370) %>%
  st_write("output/meetnetlocaties_libellen", "meetnetlocaties_libellen", driver = "ESRI Shapefile")

locaties_bosbeek <- get_locations_smp(species_group = "libellen") %>%
  filter(meetnet == "Bosbeekjuffer") %>%
  arrange(meetnet, locatie) %>%
  select(meetnet, locatie)

locaties_bosbeek %>%
  st_transform(31370) %>%
  st_write("output/meetnetlocaties_bosbeekjuffer", "meetnetlocaties_bosbeekjuffer", driver = "ESRI Shapefile")

##################################################

kempense_heidelibel <- get_meetnetten_observations(connection = con,
                                                   scheme_name = "Kempense heidelibel",
                                                   collect = TRUE) 

kempense_heidelibel_hageven <- kempense_heidelibel %>%
  filter(target_species) %>%
  filter(str_detect(location, "Hageven")) 

kempense_heidelibel_hageven_totaal <- kempense_heidelibel_hageven %>% 
  mutate(year = year(start_date)) %>%
  group_by(scheme, protocol, location, year, name_nl, scientific_name) %>%
  summarise(aantal_totaal = sum(count),
            aantal_max = max(count),
            n_bezoeken = n_distinct(visit_id)) %>%
  ungroup() %>%
  mutate(aantal_gemiddeld = round(aantal_totaal/n_bezoeken, 1))

kempense_heidelibel_hageven_totaal %>%
  write_csv2("output/aantallen_kempense_heidelibel_hageven.csv", na = "")

##################################################

variabele_en_glazen <- get_meetnetten_visits(connection = con,
                                                   scheme_name = c("Variabele waterjuffer", "Vroege glazenmaker"),
                                                   collect = TRUE) 
locations_active <- (get_meetnetten_locations(connection = con,
                                             scheme_name = c("Variabele waterjuffer", "Vroege glazenmaker")))$main_location %>%
  filter(is_active) %>%
  st_drop_geometry()

overzicht_locaties <- variabele_en_glazen %>%
  filter(location %in% locations_active$location) %>%
  group_by(location) %>%
  summarise(schemes = str_c(unique(scheme), collapse = "; ")) %>%
  ungroup()

telling_recent <- variabele_en_glazen %>%
  semi_join(locations_active, by = c("location", "scheme")) %>%
  mutate(year = year(start_date)) %>%
  group_by(location, scheme) %>%
  filter(year == max(year)) %>%
  ungroup() 

overzicht_telling_recent <- telling_recent %>%
  group_by(location, scheme, year, visit_status) %>%
  summarise(n_visits = n_distinct(visit_id)) %>%
  ungroup()

kempense_heidelibel_hageven <- kempense_heidelibel %>%
  filter(target_species) %>%
  filter(str_detect(location, "Hageven")) 

kempense_heidelibel_hageven_totaal <- kempense_heidelibel_hageven %>% 
  mutate(year = year(start_date)) %>%
  group_by(scheme, protocol, location, year, name_nl, scientific_name) %>%
  summarise(aantal_totaal = sum(count),
            aantal_max = max(count),
            n_bezoeken = n_distinct(visit_id)) %>%
  ungroup() %>%
  mutate(aantal_gemiddeld = round(aantal_totaal/n_bezoeken, 1))

kempense_heidelibel_hageven_totaal %>%
  write_csv2("output/aantallen_kempense_heidelibel_hageven.csv", na = "")

##################################################

vroedmeesterpad <- get_counts_smp() %>%
  filter(meetnet == "Vroedmeesterpad")

aantallen_vroedmeesterpad <- vroedmeesterpad %>%
  filter(primaire_soort) %>%
  select(meetnet, protocol, locatie, datum, soort_nl, soort_wet, levensstadium, activiteit, geslacht, aantal, x, y)

aantallen_vroedmeesterpad %>%
  write_csv2("output/aantallen_vroedmeesterpad.csv", na = "")

##########################################
# liiiiiiiiiiiimburg

limburg <- read_admin_areas(dsn = "provinces") %>%
  filter(name == "Limburg") %>%
  select(name) %>%
  st_transform(crs = 4326) 

locaties_limburg <- get_locations_smp() %>%
  filter(meetnet != "Algemene Vlindermonitoring") %>%
  filter(locatie_type != "sublocatie") %>%
  filter(! meetnet %in% c("Hoogveenglanslibel", "Bataafse stroommossel", "Platte schijfhoren", "Vliegend hert - inhaalslag (afgerond)")) %>%
  filter(st_is_valid(geom)) %>%
  filter(type != "optionele locatie") %>%
  st_join(limburg) 

overzicht_limburg <- locaties_limburg %>%
  st_drop_geometry() %>%
  group_by(meetnet) %>%
  summarise(deels_in_limburg = any(name == "Limburg"),
            volledig_in_limburg = all(name == "Limburg")) %>%
  ungroup()

# das, gladde slang, watervogeltellingen, bijzonder broedvodels
nt_in_meetnetten_tot <- 4

nt_in_meetnetten_limburg <- 4

totaal <- n_distinct(overzicht_limburg$meetnet) + nt_in_meetnetten_tot

totaal_limburg <- sum(!is.na(overzicht_limburg$deels_in_limburg)) + nt_in_meetnetten_limburg

totaal_limburg_volledig <- sum(!is.na(overzicht_limburg$volledig_in_limburg)) + 1 

#################################

year_planning <- 2024
year_evaluation <- c(2022, 2023)
meetnet_planning <- "Algemene Broedvogelmonitoring (ABV)"

locaties_regio <- get_locations_smp() %>%
  filter(meetnet == meetnet_planning) %>%
  filter(locatie_type == "locatie") %>%
  st_drop_geometry() %>%
  distinct(meetnet, locatie, regio)

locatie_users <- read_vc("raw/locatie_users") %>%
  filter(meetnet == meetnet_planning) %>%
  mutate(naam = str_c(first_name, last_name, sep = " "),
         type_teller = "hoofdteller") %>%
  select(meetnet, locatie, type_teller, naam, email)

locatie_users_reserve <- read_vc("raw/locatie_users_reserve") %>%
  filter(meetnet == meetnet_planning) %>%
  mutate(naam = str_c(first_name, last_name, sep = " "),
         type_teller = "reserveteller") %>%
  select(meetnet, locatie, type_teller, naam, email)

users <- read_vc("raw/meetnetten_users") %>%
  mutate(naam = str_c(first_name, last_name, sep = " ")) %>%
  select(naam, adres, gemeente, postcode) %>%
  unique()

locatie_users_all <- locatie_users %>%
  bind_rows(locatie_users_reserve) %>%
  left_join(users, by = "naam")

werkpakketten_locaties <- read_vc("raw/werkpakketten_locaties")

bezoeken_evaluatie <- read_vc("raw/bezoeken") %>%
  filter(meetnet == meetnet_planning) %>%
  filter(jaar %in% year_evaluation) %>%
  filter(jaardoel) %>%
  group_by(meetnet, locatie, jaar) %>%
  summarise(n_bezoeken = n_distinct(visit_id)) %>%
  ungroup() %>%
  mutate(voldoende_geteld = n_bezoeken >= 3) %>%
  group_by(meetnet, locatie) %>%
  summarise(voldoende_geteld = any(voldoende_geteld),
            n_bezoeken = max(n_bezoeken),
            jaar_geteld = str_c(jaar, collapse = ";")) %>%
  ungroup()

werkpakket_planning <- werkpakketten_locaties %>%
  filter(meetnet == meetnet_planning) %>%
  filter(str_detect(werkpakket, "2022|2023|2024")) %>%
  group_by(meetnet, locatie) %>%
  summarise(werkpakket = str_c(werkpakket, collapse = "; ")) %>%
  ungroup() %>%
  left_join(bezoeken_evaluatie, by = c("meetnet", "locatie")) %>%
  mutate(voldoende_geteld = ifelse(is.na(voldoende_geteld), FALSE, voldoende_geteld),
         n_bezoeken = ifelse(is.na(n_bezoeken), 0, n_bezoeken)) %>%
  filter(!voldoende_geteld) %>%
  left_join(locatie_users_all, by = c("meetnet", "locatie")) %>%
  left_join(locaties_regio, by = c("meetnet", "locatie")) %>%
  select(meetnet, regio, everything()) %>%
  arrange(regio, locatie) %>%
  filter(!is.na(naam))

write_csv2(werkpakket_planning, "output/abv_locaties_tellers_2024.csv", na = "")

##################################################################
### data roi

filename_roi <- "zwartebeek/Vallei van de Zwarte Beek.shp"

roi <- read_sf(str_c("gis/roi/", filename_roi), crs = 31370) %>%
  st_transform(4326) %>%
  mutate(in_roi = TRUE) %>%
  select(in_roi)

locaties_roi <- st_read("raw/meetnetten_locaties.gpkg", "locaties") %>%
  filter(locatie_type == "locatie",
         meetnet_type == "meetnet",
         meetnet != "Algemene Vlindermonitoring") %>%
  filter(is_active) %>%
  mutate(check = sf::st_is_valid(geom),
         geom_type = ifelse(str_detect(geom_text, "POINT"), "point", "polygon")) %>%
  filter(check) %>%
  st_join(roi) %>%
  filter(!is.na(in_roi)) %>%
  arrange(soortgroep)

roi %>%
  leaflet() %>%
  addTiles() %>%
  addPolygons() %>%
  addPolygons(data = filter(locaties_roi, geom_type == "polygon"),  color = "yellow", popup = ~str_c(meetnet, " - ", locatie)) %>%
  addCircleMarkers(data = filter(locaties_roi, geom_type == "point"),  color = "red", popup = ~str_c(meetnet, " - ", locatie))

aantallen_roi <- read_vc("raw/aantallen") %>%
  semi_join(locaties_roi, c("meetnet", "locatie")) %>%
  group_by(meetnet, protocol, locatie, datum, visit_id, soort_nl, soort_wet, levensstadium, x, y) %>%
  summarize(aantal = sum(aantal)) %>%
  ungroup() %>%
  filter(!is.na(soort_nl))

aantallen_roi_planten <- read_vc("raw/aantallen_planten") %>%
  semi_join(locaties_roi, c("meetnet", "locatie")) %>%
  select(meetnet, protocol, locatie, datum, visit_id, soort_nl, soort_wet, code, beschrijving_floroncode) %>%
  filter(!is.na(soort_nl))

aantallen_roi_abv <- read_vc("raw/aantallen_abv") %>%
  semi_join(locaties_roi, c("meetnet", "locatie")) %>%
  group_by(meetnet, protocol, locatie, datum, visit_id, soort_nl, soort_wet) %>%
  summarize(aantal = sum(aantal)) %>%
  ungroup() %>%
  filter(!is.na(soort_nl))

tellingen_roi <- aantallen_roi %>%
  bind_rows(aantallen_roi_abv) %>%
  bind_rows(aantallen_roi_planten) %>%
  arrange(meetnet, locatie, datum, soort_nl)

write_csv2(tellingen_roi, "processed/tellingen_roi.csv") 

st_write(locaties_roi, "processed/locaties_roi.gpkg")

locaties_roi %>%
  st_drop_geometry() %>%
  select(meetnet, locatie) %>%
  filter(meetnet != "Heivlinder") %>%
  write_csv2("processed/meetnetlocaties_zwarte_beek.csv")

tellingen_roi %>%
  filter(meetnet != "Heivlinder") %>%
  write_csv2("processed/tellingen_zwarte_beek.csv")
  

#### vuursalmander

locaties_select <- c("Pyreneeën (Ter Guchten)", "Hayesbos", "Steenbergbos", "Trimpont", "Kapellenbos", "Hoog Deurne - Tombele")

observations <- get_meetnetten_observations(connection = con,
                                            scheme_name = "Vuursalamander",
                                            collect = TRUE)
visits <- get_meetnetten_visits(connection = con,
                                      scheme_name = "Vuursalamander",
                                      collect = TRUE)

locatie_vuursalamander <- get_meetnetten_locations(con,
                                                   scheme_name = "Vuursalamander") 

main_location <- locatie_vuursalamander$main_locations %>%
  st_drop_geometry() %>%
  distinct(location, is_active, is_sample)

locatie_vuursalamander_punt <- locatie_vuursalamander$sublocations %>%
  st_point_on_surface() 

locatie_vuursalamander_punt <- locatie_vuursalamander_punt %>%
  st_drop_geometry() %>%
  mutate(x_coord = st_coordinates(locatie_vuursalamander_punt)[,1],
         y_coord = st_coordinates(locatie_vuursalamander_punt)[,2]) %>%
  select(location, x_coord, y_coord)

observations_vuursalamander <- observations %>%
  left_join(select(visits, visit_id, for_analysis, for_targets), by = "visit_id") %>%
  left_join(main_location, by = "location") %>%
  left_join(locatie_vuursalamander_punt, by = "location") %>%
  mutate(coord_gps = !is.na(x),
         lon = ifelse(is.na(x), x_coord, x),
         lat = ifelse(is.na(y), y_coord, y)) %>%
  select(scheme, protocol, location, is_active, is_sample, start_date, for_analysis, for_targets, name_nl, scientific_name, life_stage, count, coord_gps, lat, lon) %>%
  filter(!is.na(count))

write_excel_csv2(observations_vuursalamander, "output/observations_vuursalamander.csv")


locatie_vuursalamander <- get_meetnetten_locations(con,
                                             scheme_name = "Vuursalamander")

main_loc <- locatie_vuursalamander$main_locations %>%
  filter(location %in% locaties_select) 

sublocatie <- locatie_vuursalamander$sublocations %>%
  filter(location %in% locaties_select) %>%
  select(scheme, location)

sublocatie %>%
  st_write("output/transecten_vuursalamander.shp", delete_dsn = TRUE)

##########
## argusvlinder

arguslocaties <- aantallen %>%
  filter(meetnet == "Argusvlinder") %>%
  distinct(meetnet, locatie)

argus_secundair <- aantallen %>%
  filter(soort_nl == "Argusvlinder") %>%
  filter(!primaire_soort) %>%
  filter(! locatie %in% arguslocaties$locatie) %>%
  group_by(meetnet, visit_id, locatie, datum, sublocatie, primaire_soort, soort_nl) %>%
  summarise(aantal = sum(aantal)) %>%
  ungroup() %>%
  arrange(meetnet, locatie, datum)
  

write_csv2(argus_secundair, "output/argusvlinder_secundair.csv")

##########################
# overzicht vleermuizen

meetnet_select <- "Vleermuizen - Wintertellingen"

locaties <- get_locations_smp() %>%
  filter(meetnet == meetnet_select) 

provincies <- read_admin_areas(dsn = "provinces") %>%
  select(provincie = name)

hoofdlocaties <- locaties %>%
  st_transform(crs = 31370) %>%
  st_join(provincies) %>%
  st_drop_geometry() %>%
  filter(is_active) %>%
  filter(locatie_type == "locatie") %>%
  mutate(hoofdteller =str_c(first_name, " ", last_name)) %>%
  select(meetnet, locatie, tellocatie_type, eurobats = is_sample, regio, provincie, hoofdteller)

bezoeken <- get_meetnetten_visits(con, scheme_name = meetnet_select, collect = TRUE) %>%
  filter(start_date >= "2024-09-01")

aantallen <- get_meetnetten_observations(con, scheme_name = meetnet_select, collect = TRUE) %>%
  filter(start_date >= "2024-09-01")

aantallen_locatie <- aantallen %>%
  filter(!is.na(name_nl)) %>%
  group_by(visit_id, locatie = location, doelsoort = target_species, naam_nl = name_nl, naam_wet = scientific_name) %>%
  summarise(aantal_totaal =sum(count)) %>%
  ungroup()

bezoeken_aantal <- bezoeken %>%
  select(meetnet = scheme, locatie = location, visit_id, datum = start_date, datum_invoer = date_created, bezoek_status = visit_status, notes) %>%
  left_join(aantallen_locatie, by = c("visit_id", "locatie"))

bezoeken_locatie <- hoofdlocaties %>%
  left_join(bezoeken_aantal, by = c("meetnet", "locatie")) %>%
  arrange(locatie)

bezoeken_locatie %>%
  mutate(notes = str_remove(notes, "\\+")) %>%
  write_csv2("output/overzicht_vleermuizen_wintertellingen_2024_2025_2025-07-03.csv", na = "")

######
libellen <- get_meetnetten_observations(connection = con, species_group = "libellen", collect = TRUE)

libellen_locaties <- (get_meetnetten_locations(connection = con, species_group = "libellen"))$main_locations

libellen_locaties_points <- libellen_locaties %>%
  st_point_on_surface() 

libellen_locaties_points <- libellen_locaties_points %>%
  mutate(x = st_coordinates(libellen_locaties_points)[,1],
         y = st_coordinates(libellen_locaties_points)[,2]) %>%
  st_drop_geometry() %>%
  select(scheme, location, x, y)

libellen %>%
  write_csv2("output/meetnetten_libellen.csv", na = "")

libellen_locaties %>%
  st_write("output/meetnetten_libellen_locaties.gpkg")

libellen_app <- libellen %>%
  filter(!is.na(x)) %>%
  mutate(coord_type = "GPS coordinates recorded by observer")

libellen_website <- libellen %>%
  filter(is.na(x)) %>%
  select(-x, -y) %>%
  left_join(libellen_locaties_points, by = c("scheme", "location")) %>%
  mutate(coord_type = "Location name recorded by observer")

libellen_all <- libellen_app %>%
  bind_rows(libellen_website) %>%
  arrange(scheme, location, start_date)

libellen_all %>%
  write_csv2("output/meetnetten_libellen_xy.csv", na = "")

vlinders <- get_meetnetten_observations(connection = con, 
                                                 scheme_name = c("Heivlinder", "Argusvlinder", "Aardbeivlinder"), 
                                                 collect = TRUE) %>%
  filter(target_species)

vlinders %>%
  select(-x,-y) %>%
  write_csv2("output/data_vlinders.csv", na = "")


######
check <- get_meetnetten_schemes(con)

locaties_hazelmuis <- get_meetnetten_locations(con,
                                                scheme_name = "Hazelmuis - Nestbuizen")

locaties_nestbuizen <- locaties_hazelmuis$sublocations

locaties_nestbuizen <- locaties_nestbuizen %>%
  select(meetnet = scheme, gebied = location, nestbuis = sublocation)

locaties_nestbuizen %>%
  st_transform(31370) %>%
  st_write("output/hazelmuis_nestbuizen.shp", delete_dsn = TRUE)


#### transecten vlinders

locaties_vlinders <- get_meetnetten_locations(con, species_group = "dagvlinders") 

transecten <- locaties_vlinders$sublocations %>%
  filter(st_geometry_type(geom) == "LINESTRING") %>%
  st_drop_geometry() %>%
  group_by(scheme, location) %>%
  summarise(n_transecten_actief = sum(is_active),
            n_transecten_tot = n()) %>%
  ungroup()
  
hoofdlocaties <- locaties_vlinders$main_locations %>%
  st_drop_geometry()

hoofdlocaties_zondertransecten <- hoofdlocaties %>%
  left_join(transecten, by = c("scheme", "location")) %>%
  filter(scheme != "Algemene Vlindermonitoring") %>%
  filter(scheme != "Gentiaanblauwtje") %>%
  filter(is_active) %>%
  filter(is_sample) %>%
  filter(is.na(n_transecten_tot)) %>%
  select(scheme, location, is_active, is_sample)

hoofdlocaties_zondertransecten %>%
  write_csv2("output/vlindertransecten_missing_2025-09-23.csv")

##### kamsalamander

counts_kamsalamander <- get_meetnetten_observations(connection = con, 
                                                    scheme_name = c("Kamsalamander"), 
                                                    collect = TRUE) %>%
  filter(target_species)

visits_kamsalamander <- get_meetnetten_visits(connection = con, 
                                              scheme_name = c("Kamsalamander"), 
                                              collect = TRUE)

locations_kamsalamander <- get_meetnetten_locations(connection = con, 
                                                    scheme_name = c("Kamsalamander"))

locations_kamsalamander <- locations_kamsalamander$main_locations %>%
  st_transform(crs = 31370)

locations_kamsalamander <- locations_kamsalamander %>%
  st_drop_geometry() %>%
  mutate(x = st_coordinates(locations_kamsalamander)[,1],
         y = st_coordinates(locations_kamsalamander)[,2])

data_kamsalamander <- visits_kamsalamander %>%
  select(scheme, protocol, location, start_date, visit_status, for_analysis, notes, visit_id) %>%
  left_join(counts_kamsalamander %>%
              select(visit_id, sample_id, name_nl, scientific_name, sex, life_stage, count),
            by = "visit_id") %>%
  left_join(locations_kamsalamander %>%
              select(location, is_sample, is_active, x, y),
            by = "location")

fuik_nrs <- data_kamsalamander %>%
  filter(protocol == "Amfibieën - Fuiken") %>%
  distinct(visit_id, sample_id) %>%
  group_by(visit_id) %>%
  mutate(fuik_nr = rank(sample_id)) %>%
  ungroup()

data_kamsalamander <- data_kamsalamander %>%
  left_join(fuik_nrs, by = c("visit_id", "sample_id")) %>%
  arrange(start_date, fuik_nr) %>%
  select(scheme, protocol, location, is_sample, x, y, start_date, visit_status, fuik_nr, name_nl, scientific_name, sex, life_stage, count, notes)

data_kamsalamander %>%
  write_csv2("output/data_meetnet_kamsalamander_2026-06-10.csv")

counts_kamsalamander <- get_meetnetten_observations(connection = con, 
                                                  scheme_name = c("Kamsalamander"), 
                                                  collect = TRUE) %>%
  filter(target_species)

visits_kamsalamander <- get_meetnetten_visits(connection = con, 
                                              scheme_name = c("Kamsalamander"), 
                                              collect = TRUE)

locations_kamsalamander <- get_meetnetten_locations(connection = con, 
                                                    scheme_name = c("Kamsalamander"))

ecoregions <- read_ecoregions()
provincies <- read_admin_areas(dsn = "provinces")

locations_kamsalamander <- locations_kamsalamander$main_locations %>%
  st_transform(crs = 31370) %>%
  st_join(provincies %>%
            select(provincie = name)) %>%
  st_join(ecoregions %>%
            select(ecoregio = region_name))

locations_kamsalamander <- locations_kamsalamander %>%
  st_drop_geometry() %>%
  mutate(x = st_coordinates(locations_kamsalamander)[,1],
         y = st_coordinates(locations_kamsalamander)[,2])

data_kamsalamander <- visits_kamsalamander %>%
  select(scheme, protocol, location, start_date, visit_status, for_analysis, notes, visit_id) %>%
  left_join(counts_kamsalamander %>%
              select(visit_id, sample_id, name_nl, scientific_name, sex, life_stage, count),
            by = "visit_id") %>%
  left_join(locations_kamsalamander %>%
              select(location, provincie, ecoregio, is_sample, is_active, x, y),
            by = "location")

fuik_nrs <- data_kamsalamander %>%
  filter(protocol == "Amfibieën - Fuiken") %>%
  distinct(visit_id, sample_id) %>%
  group_by(visit_id) %>%
  mutate(fuik_nr = rank(sample_id)) %>%
  ungroup()

data_kamsalamander <- data_kamsalamander %>%
  left_join(fuik_nrs, by = c("visit_id", "sample_id")) %>%
  arrange(start_date, fuik_nr) %>%
  select(scheme, protocol, location, ecoregio, provincie, is_sample, x, y, start_date, visit_status, fuik_nr, name_nl, scientific_name, sex, life_stage, count, notes)

data_kamsalamander %>%
  write_csv2("output/data_meetnet_kamsalamander_2026-06-10.csv")

overzicht_kustduinen <- data_kamsalamander %>%
  filter(ecoregio == "Ecoregio van de kustduinen") %>%
  mutate(levensstadium = ifelse(str_detect(protocol, "Fuik"), "adulten en juvenielen", "larven")) %>%
  group_by(scheme, location, x, y, protocol, start_date, visit_status, levensstadium) %>%
  summarise(count = sum(count),
            aantal_fuiken = n_distinct(fuik_nr)) %>%
  ungroup() %>%
  mutate(aantal_fuiken = ifelse(str_detect(protocol, "Fuik"), aantal_fuiken, NA)) %>%
  filter(visit_status == "Conform protocol")

overzicht_kustduinen %>%
  write_csv2("output/meetnet_kamsalamander_kustduinen_2026-03-09.csv")

data_kamsalamander %>%
  st_as_sf(coords = c("x", "y"), crs = 31370) %>%
  st_transform(crs = 4326) %>%
  leaflet() %>%
  addTiles() %>%
  addCircleMarkers(opacity = 0.2, color =~ifelse(is_sample, "blue", "yellow"))

##### kamsalamander Tommelen

counts_kamsalamander <- get_meetnetten_observations(connection = con, 
                                                    scheme_name = c("Kamsalamander"),
                                                    collect = TRUE) %>%
  filter(str_detect(str_to_lower(location), "tommelen")) 

visits_kamsalamander <- get_meetnetten_visits(connection = con, 
                                              scheme_name = c("Kamsalamander"), 
                                              collect = TRUE) %>%
  filter(str_detect(str_to_lower(location), "tommelen")) 

locations_kamsalamander <- (get_meetnetten_locations(connection = con, 
                                                    scheme_name = c("Kamsalamander")))$main_locations %>%
  st_transform(crs = 31370)

locations_kamsalamander <- locations_kamsalamander %>%
  st_drop_geometry() %>%
  mutate(x = st_coordinates(locations_kamsalamander)[,1],
         y = st_coordinates(locations_kamsalamander)[,2])

data_kamsalamander <- visits_kamsalamander %>%
  select(scheme, protocol, location, start_date, visit_status, for_analysis, notes, visit_id) %>%
  left_join(counts_kamsalamander %>%
              select(visit_id, sample_id, target_species, name_nl, scientific_name, sex, life_stage, count),
            by = "visit_id") %>%
  left_join(locations_kamsalamander %>%
              select(location, is_sample, is_active, x, y),
            by = "location")

fuik_nrs <- data_kamsalamander %>%
  filter(protocol == "Amfibieën - Fuiken") %>%
  distinct(visit_id, sample_id) %>%
  group_by(visit_id) %>%
  mutate(fuik_nr = rank(sample_id)) %>%
  ungroup()

data_kamsalamander <- data_kamsalamander %>%
  left_join(fuik_nrs, by = c("visit_id", "sample_id")) %>%
  arrange(start_date, location, fuik_nr, desc(target_species), name_nl, sex) %>%
  select(scheme, protocol, location, is_sample, x, y, start_date, visit_status, fuik_nr, target_species, name_nl, scientific_name, sex, life_stage, count, notes)

leefgebied <- get_covariates_smp() %>%
  filter(meetnet == "Kamsalamander") %>%
  inner_join(visits_kamsalamander, by = "visit_id") %>%
  filter(str_detect(str_to_lower(location), "tommelen")) %>%
  filter(waarde != "niet bekeken/niet van toepassing") 

leefgebied_wide <- leefgebied %>%
  select(location, start_date, bezoekvariabele, waarde) %>%
  mutate(bezoekvariabele = str_replace_all(bezoekvariabele, " ", "_")) %>%
  pivot_wider(names_from = bezoekvariabele, values_from = waarde) %>%
  select(-aantal_keer_geschept, -zoekinspanning) %>%
  mutate(aanwezigheid_vis = ifelse(aanwezigheid_vis == "FALSE", "nee",
                                   ifelse(aanwezigheid_vis == "TRUE", "ja", aanwezigheid_vis)),
         permanente_waterkolom = ifelse(permanente_waterkolom == "FALSE", "nee",
                                        ifelse(permanente_waterkolom == "TRUE", "ja", permanente_waterkolom)))

data_kamsalamander %>%
  write_csv2("output/aantallen_meetnet_kamsalamander_tommelen_2026-01-26.csv", na = "")

leefgebied_wide %>%
  write_csv2("output/leefgebied_meetnet_kamsalamander_tommelen_2026-01-26.csv", na = "")

####

gerande_oeverspin <- get_meetnetten_locations(connection = con,
                                              scheme_name = "Gerande oeverspin")
gerande_oeverspin <- gerande_oeverspin$main_locations

bezoeken_go <- get_meetnetten_visits(con, scheme_name = "Gerande oeverspin") %>%
  collect()

te_bezoeken <- gerande_oeverspin %>%
  st_drop_geometry() %>%
  anti_join(bezoeken_go, by = "location")


###

meetnetkenm <- get_characteristics_smp()

meetnetten_eps <- meetnetkenm %>%
  filter(type_soort == "EPS")

meetnetten_hr <- meetnetten_eps %>%
  filter(soortgroep != "vogels")

bezoeken <- read_vc(file = "bezoeken", root = "raw") %>%
  filter(meetnet != "Algemene Vlindermonitoring")
medetellers <- read_vc("raw/medetellers")

bezoeken_tellers <- bezoeken %>%
  mutate(teller = hoofdteller,
         teller_type = "hoofdteller") %>% 
  select(soortgroep, meetnet, protocol, locatie, jaar, datum, visit_id, bezoek_status, hoofdteller) %>%
  left_join(medetellers %>%
              mutate(medeteller = str_c(first_name, " ", last_name)) %>%
              select(visit_id, medeteller),
            by = "visit_id") %>%
  pivot_longer(cols = c(hoofdteller, medeteller), 
               names_to = "teller_type", 
               values_to = "teller_naam") %>%
  filter(!is.na(teller_naam))

bezoeken_tellers_overzicht <- bezoeken_tellers %>%
  filter(jaar >= 2016) %>%
  group_by(jaar) %>%
  summarise(n_tellers = n_distinct(teller_naam),
            n_locaties = n_distinct(locatie, meetnet),
            n_tellingen = n_distinct(visit_id)) %>%
  ungroup()

tellingen_HR <- bezoeken_tellers %>%
  filter(meetnet %in% meetnetten_hr$meetnet) %>%
  filter(jaar >= 2019,
         jaar <= 2024) %>%
  summarise(meetnetten = str_c(unique(meetnet), collapse = "; "),
            tellers = n_distinct(teller_naam),
            tellingen = n_distinct(visit_id),
            locaties = n_distinct(locatie, meetnet))


###########################################

locaties <- get_locations_smp()

visits <- get_meetnetten_visits(con)

meetnetkenm <- get_characteristics_smp()

md <- read_csv("raw/20260609_intersectsmilitarydomain.csv") 

md <- md %>%
  select(meetnet = project, locatie = location_name, intersects_military_domain)

meetnetkenm_locaties <- meetnetkenm %>%
  filter(actief == 1) %>%
  distinct(meetnet, type_selectie = type) 

locaties_main <- locaties %>%
  filter(locatie_type == "locatie") %>%
  filter(is_active) %>%
  inner_join(meetnetkenm_locaties, by = "meetnet") %>%
  left_join(md, by = c("meetnet", "locatie")) %>%
  filter(meetnet_type == "meetnet") %>%
  mutate(type_selectie = ifelse(type_selectie == "Pilootproject", "Steekproef", type_selectie)) %>%
  select(soortgroep, meetnet, locatie, type_selectie, type_locatie = type, intersects_military_domain) %>%
  filter(intersects_military_domain) %>%
  st_transform(31370) %>%
  st_buffer(1)
 
visits_md <- visits %>%
  collect() %>%
  rename(meetnet = scheme, locatie = location) %>%
  semi_join(locaties_main, by = c("meetnet", "locatie")) %>%
  mutate(jaar = year(start_date),
         protocol = str_remove(protocol, " \\(v1\\)")) %>%
  group_by(meetnet, locatie) %>%
  summarise(jaar_telling = str_c(unique(jaar), collapse = "; "),
            protcol = str_c(unique(protocol), collapse = "; ")) %>%
  ungroup()

locaties_main <- locaties_main %>%
  left_join(visits_md, by = c("meetnet", "locatie"))

transecten <- get_transects_smp()

transecten_md <- transecten %>%
  semi_join(locaties_main %>%
              st_drop_geometry(),
            by = c("meetnet", "locatie")) %>%
  select(meetnet, locatie, sublocatie) %>%
  st_transform(31370)

locaties_main %>%
  st_write("output/soortenmeetnetten_md.gpkg", "locaties", delete_dsn = TRUE)

transecten_md %>%
  st_write("output/soortenmeetnetten_md.gpkg", "transecten")


###

locaties <- get_meetnetten_locations(connection = con)

meetnetten_actief <- get_characteristics_smp() %>%
  filter(actief == 1) %>%
  filter(!meetnet %in% "Otter") %>%
  filter(soortgroep != "vleermuizen")

locaties_soorten <- locaties$main_locations %>%
  filter(!scheme %in% c("Algemene Broedvogelmonitoring (ABV)", "Vleermuizen - Wintertellingen", "Algemene Vlindermonitoring")) %>%
  filter(is_sample, is_active) %>%
  filter(scheme %in% c(meetnetten_actief$meetnet)) %>%
  st_transform(31370)

locaties_soorten_punten <- locaties_soorten %>%
  filter(st_geometry_type(geom) == "POINT")

path <- "G:/Mijn Drive/Soorten_TW/BeheerMeetnetlocaties/Metadata/Percelen_Vlaamse_en_lokale_overheidsinstanties_20251022_Shapefile/Shapefile"

percelen_overheid  <- st_read(file.path(path, "percvlo.shp"))

unique(percelen_overheid$SYMBEST)

percelen_overheid_select <- percelen_overheid %>%
  filter(SYMBEST %in% c("recreatie", "overig groen", "landbouw", "bos", "natuur en reservaat"))

anb_gebied <- st_read("gis/anb/am_patdat_lb72.gpkg")

natuurgebied <- st_read("gis/enr/enr_percelen_2016-02-09.shp") %>%
  select(reservaat = Reservaat, beheerder = Beheerder)

percelen_overheid_aggr <- percelen_overheid_select %>%
  rename(bestemming = SYMBEST, beheerder_overheid = NAAMBEH) %>%
  group_by(bestemming, beheerder_overheid) %>%
  summarise(n_pol = n()) %>%
  ungroup()

natuurgebied_aggr <- natuurgebied %>%
  group_by(reservaat, beheerder) %>%
  summarise(n_pol = n()) %>%
  ungroup()

anb_gebied_aggr <- anb_gebied %>%
  select(domein_id = id, domeinnaam) %>%
  group_by(domein_id, domeinnaam) %>%
  summarise(n_pol = n()) %>%
  ungroup() %>%
  st_transform(31370)

locaties_soorten_punten <- locaties_soorten %>%
  filter(st_geometry_type(geom) == "POINT") %>%
  st_buffer(100) %>%
  st_join(natuurgebied_aggr) %>%
  st_join(anb_gebied_aggr) %>%
  st_join(percelen_overheid_aggr) %>%
  mutate(prive = is.na(domein_id) & is.na(reservaat) & is.na(bestemming)) %>%
  st_drop_geometry()

locaties_punten_prive <- locaties_soorten_punten %>%
  distinct(species_group, scheme, location, prive)
  
locaties_soorten_pol <- locaties_soorten %>%
  filter(st_geometry_type(geom) != "POINT") %>%
  st_buffer(1) %>%
  mutate(area_pol = round(drop_units(st_area(geom))))

locaties_soorten_pol_enr <- locaties_soorten_pol %>%
  st_intersection(natuurgebied_aggr) %>%
  filter(!is.na(reservaat)) %>%
  mutate(area_pol = round(drop_units(st_area(geom)))) %>%
  st_drop_geometry() %>%
  group_by(scheme, location) %>%
  summarise(area_enr = sum(area_pol)) %>%
  ungroup()

locaties_soorten_pol_anb <- locaties_soorten_pol %>%
  st_intersection(anb_gebied_aggr) %>%
  filter(!is.na(domein_id)) %>%
  mutate(area_pol = round(drop_units(st_area(geom)))) %>%
  st_drop_geometry() %>%
  group_by(scheme, location) %>%
  summarise(area_anb = sum(area_pol)) %>%
  ungroup()

locaties_soorten_pol_openbaar <- locaties_soorten_pol %>%
  st_intersection(percelen_overheid_aggr) %>%
  filter(!is.na(bestemming)) %>%
  mutate(area_pol = round(drop_units(st_area(geom)))) %>%
  st_drop_geometry() %>%
  group_by(scheme, location) %>%
  summarise(area_openbaar = sum(area_pol)) %>%
  ungroup()

locaties_soorten_pol_prive <- locaties_soorten_pol %>%
  st_drop_geometry() %>%
  left_join(locaties_soorten_pol_enr, by = c("scheme", "location")) %>%
  left_join(locaties_soorten_pol_anb, by = c("scheme", "location")) %>%
  left_join(locaties_soorten_pol_openbaar, by = c("scheme", "location")) %>%
  mutate(area_anb = ifelse(is.na(area_anb), 0, area_anb),
         area_enr = ifelse(is.na(area_enr), 0, area_enr),
         area_openbaar = ifelse(is.na(area_openbaar), 0, area_openbaar),
    prop_prive = round((area_pol - area_anb - area_enr) / area_pol * 100),
    prop_prive2 = round((area_pol - area_openbaar) / area_pol * 100),
    prive = pmin(prop_prive, prop_prive2) > 85)
  
locaties_prive <- locaties_punten_prive %>%
  mutate(prop_prive = 100,
         geometrie_locatie = "punt") %>%
  bind_rows(locaties_soorten_pol_prive %>%
              mutate(prop_prive = pmax(prop_prive, prop_prive2),
                     geometrie_locatie = "polygoon")) %>%
  mutate(prive = ifelse(scheme == "Rivierrombout", FALSE, prive))

check <- locaties_prive %>%
  group_by(scheme, location) %>%
  filter(n() > 1)

meetnetlocaties_prive <- locaties_prive %>%
  filter(prive) %>%
  select(species_group, scheme, location, geometrie_locatie, prop_prive)

meetnetlocaties_prive |>
  write_excel_csv2("output/privelocaties.csv")

overzicht_prive <- locaties_prive %>%
  group_by(prive) %>%
  summarise(n = n()) %>%
  ungroup()

overzicht_soortgroep_prive <- locaties_prive %>%
  group_by(species_group) %>%
  mutate(n_locaties = n()) %>%
  ungroup() %>%
  group_by(species_group, prive, n_locaties) %>%
  summarise(n_prive = n()) %>%
  ungroup() %>%
  filter(prive) %>%
  mutate(prop_prive = round(n_prive/n_locaties, 2))

overzicht_meetnet_prive <- locaties_prive %>%
  group_by(species_group, scheme) %>%
  mutate(n_locaties = n()) %>%
  ungroup() %>%
  group_by(species_group, scheme, prive, n_locaties) %>%
  summarise(n_prive = n()) %>%
  ungroup() %>%
  filter(prive) %>%
  mutate(prop_prive = round(n_prive/n_locaties, 2))
