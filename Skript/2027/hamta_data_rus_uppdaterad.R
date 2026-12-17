# Skript som hämtar data och skapar figurer/variabler som används för att skapa markdown-rapporten. Det finns två alternativ för skriptet:

# 1: Kör skriptet utan att uppdatera data - sätt variabeln uppdatera_data till FALSE. Då läses den senast sparade versionen av R-studio global environment in.
# Detta är ett bra alternativ om man enbart vill ändra text eller liknande, men inte uppdatera data.

# 2: Uppdatera data - sätt variabeln uppdatera_data till TRUE. Då uppdateras data, alla figurer skapas på nytt och en ny enviroment sparas.
# Tar längre tid (ett par minuter) och medför en risk att text inte längre är aktuell då figurer har uppdaterats med nya data.


uppdatera_data = FALSE
spara_figurer = FALSE                   # funkar bara om uppdatera_data är TRUE

if(uppdatera_data == TRUE){
  
  cat("Hämtning av data påbörjad\n\n")
  start_time <- Sys.time()
  
  # OBS! Ska sättas till FALSE när skriptet går i produktion - men kan stängas av genom att sätta till TRUE för att se att alla skript fungerar som de ska
  # skriptet är till för att hantera rcurl-fel och inte vanliga fel som ju inte blir bättre av att man försöker flera gånger. =)
  source("https://raw.githubusercontent.com/Region-Dalarna/funktioner/main/func_API.R")
  hoppa_over_felhantering = FALSE
  
  if (!require("pacman")) install.packages("pacman")
  p_load(here,
         tidyverse)
  
  output_mapp_figur = here("Diagram","/")
  
  #########################################
  ####    Ett klimatsmart Dalarna     #####
  #########################################
  
  ## Skogsmark
  gg_skogsmark <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_skogsmark_scb(
      region = "20",
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      diag_areal = TRUE,
      diag_andel = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  ar_min_skogsmark <- as.character(min(skogsmark_df$år))
  ar_max_skogsmark <- as.character(max(skogsmark_df$år))
  
  areal_skogsmark_forandring_procent <-round(((skogsmark_df %>% filter(år==max(år)) %>% .$area_hektar/skogsmark_df %>% filter(år==min(år)) %>% .$area_hektar)-1)*100,0)
  areal_skogsmark_min_ar <- format(skogsmark_df %>% filter(år==min(år)) %>% .$area_hektar,big.mark=" ")
  areal_skogsmark_max_ar <- format(skogsmark_df %>% filter(år==max(år)) %>% .$area_hektar,big.mark=" ")
  
  andel_skogsmark_min_ar <- round(skogsmark_df %>% filter(år==min(år)) %>% .$area_procent,0)
  andel_skogsmark_max_ar <- round(skogsmark_df %>% filter(år==max(år)) %>% .$area_procent,0)
  
  ## Betesmark
  gg_betesmark <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_betesmark_kolada(
      region = "20",
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  ar_min_betesmark <- as.character(min(betesmark_df$ar))
  ar_max_betesmark <- as.character(max(betesmark_df$ar))
  
  forandring_betsmark <- abs(round(((betesmark_df %>% filter(ar == max(ar),variabel_kort == "Total betesmark") %>% .$varde/betesmark_df %>% filter(ar == min(ar),variabel_kort == "Total betesmark") %>% .$varde)-1)*100,0))
  betesmark_tot_min_ar <- format(betesmark_df %>% filter(ar == min(ar),variabel_kort == "Total betesmark") %>% .$varde,big.mark=" ")
  betesmark_tot_max_ar <- format(betesmark_df %>% filter(ar == max(ar),variabel_kort == "Total betesmark") %>% .$varde,big.mark=" ")
  
  andel_slatterang_min_ar <- gsub("\\.","\\,",round((betesmark_df %>% filter(ar == min(ar),variabel_kort == "Slåtteräng") %>% .$varde/betesmark_df %>% filter(ar == min(ar),variabel_kort == "Total betesmark") %>% .$varde)*100,1))
  andel_slatterang_max_ar <- gsub("\\.","\\,",round((betesmark_df %>% filter(ar == max(ar),variabel_kort == "Slåtteräng") %>% .$varde/betesmark_df %>% filter(ar == max(ar),variabel_kort == "Total betesmark") %>% .$varde)*100,1))
  
  
  ## Vatten
  gg_vatten <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_vatten_kolada(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      diag_tid = TRUE,
      diag_jmf_senaste_ar = TRUE,
      returnera_data = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  ## Elbilar och laddhybrider
  gg_elbilar <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_elbilar_kolada(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  elbilar_min_ar <- min(elbilar_df$ar)
  elbilar_max_ar <- max(elbilar_df$ar)
  
  elbilar_andel_max_ar_Dalarna <- round(elbilar_df %>% filter(ar == max(ar),region == "Dalarna") %>% .$varde %>% sum(),0)
  elbilar_andel_max_ar_Stockholm <-  round(elbilar_df %>% filter(ar == max(ar),region == "Stockholm") %>% .$varde %>% sum(),0)
  
  ## Kollektivt resande - Senare. KVAR!!
  source(here("Skript","diagram_kollektivt_resande.R"))
  gg_kollektivt_resande <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    diagram_kollektivt_resande(region_vekt = "20",
                               output_mapp = output_mapp_figur,
                               returnera_data = TRUE,
                               diag_andel_per_invanare = TRUE,
                               diag_marknadsandel = TRUE,
                               ggobjektfilnamn_utan_tid = TRUE,
                               spara_figur = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  # Resor per invånare
  resande_per_person_min_ar <- min(kollektivt_resande_df$ar)
  resande_per_person_max_ar <- max(kollektivt_resande_df$ar)
  resande_per_person_min_ar_varde <- kollektivt_resande_df %>% filter(ar == min(ar)) %>% .$varde
  resande_per_person_max_ar_varde <- round(kollektivt_resande_df %>% filter(ar == max(ar)) %>% .$varde,0)
  
  # Marknadsandel
  resande_marknadsandel_min_ar <- min(resande_marknadsandel_df$year)
  resande_marknadsandel_max_ar <- max(resande_marknadsandel_df$year)
  resande_marknadsandel_2021 <- resande_marknadsandel_df %>% filter(kpi == "Marknadsandel_procent", year == 2021) %>% .$value
  resande_marknadandel_min_ar_varde <- resande_marknadsandel_df %>% filter(kpi == "Marknadsandel_procent", year == min(year)) %>% .$value
  resande_marknadsandel_max_ar_varde <- resande_marknadsandel_df %>% filter(kpi == "Marknadsandel_procent", year == max(year)) %>% .$value
  
  okning_minskning_marknadsandel_klartext <- ifelse(resande_marknadsandel_df %>% filter(kpi == "Marknadsandel_procent", year == max(year)) %>% .$value>resande_marknadsandel_df %>% filter(kpi == "Marknadsandel_procent", year == min(year)) %>% .$value,"ökat","minskat")
  forandring_marknadsandel <- abs(resande_marknadsandel_df %>% filter(kpi == "Marknadsandel_procent", year == max(year)) %>% .$value -resande_marknadsandel_df %>% filter(kpi == "Marknadsandel_procent", year == min(year)) %>% .$value)
  
  ## Avfall
  gg_avfall <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_avfall_kolada(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  avfall_min_ar <- min(avfall_df %>% filter(variabel_kort== "Insamlat kommunalt avfall totalt, kg/invånare (justerat)") %>% .$ar)
  avfall_max_ar <- max(avfall_df %>% filter(variabel_kort== "Insamlat kommunalt avfall totalt, kg/invånare (justerat)") %>% .$ar)
  
  avfall_per_person_min_ar <- avfall_df %>% filter(ar == avfall_min_ar,variabel_kort == "Insamlat kommunalt avfall totalt, kg/invånare (justerat)") %>% .$varde
  avfall_per_person_max_ar <- round(avfall_df %>% filter(ar == avfall_max_ar,variabel_kort == "Insamlat kommunalt avfall totalt, kg/invånare (justerat)") %>% .$varde,0)
  
  avfall_brp_min_ar <- min(avfall_brp_df$ar)
  avfall_brp_max_ar <- max(avfall_brp_df$ar)
  
  avfall_brp_min_ar_varde <- format(plyr::round_any(avfall_brp_df %>% filter(ar == min(ar)) %>%  .$avfallbrp,10),big.mark = " ")
  avfall_brp_max_ar_varde <- format(plyr::round_any(avfall_brp_df %>% filter(ar == max(ar)) %>%  .$avfallbrp,10),big.mark = " ")
  
  ## Utsläpp
  gg_utslapp <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_vaxthusgaser_kolada(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      diag_bransch = TRUE,
      diag_per_invanare = TRUE,
      returnera_data = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  utslapp_min_ar <- min(vaxthusgaser_df$ar)
  utslapp_max_ar <- max(vaxthusgaser_df$ar)
  utslapp_min_ar_per_person <- gsub("\\.",",",round(vaxthusgaser_df %>% filter(ar == min(ar),variabel_kort == "Utsläpp per invånare",region == "Dalarna") %>% .$varde,1))
  utslapp_max_ar_per_person <- gsub("\\.",",",round(vaxthusgaser_df %>% filter(ar == max(ar),variabel_kort == "Utsläpp per invånare",region == "Dalarna") %>% .$varde,1))
  
  # Beräknar förändringar som krävs för att uppnå mål samt hur vi förändrats sedan 2015
  years <- 2045 - as.integer(max(vaxthusgaser_df$ar))
  slut_ar_varde = 1.25
  borjan_varde = vaxthusgaser_df %>% filter(ar == max(ar),variabel_kort == "Utsläpp per invånare",region == "Dalarna") %>% .$varde
  behovd_minskning <- round(abs(((slut_ar_varde / borjan_varde)^(1 / years) - 1) * 100),0)
  
  utslapp_2015 = vaxthusgaser_df %>% filter(ar == 2015,variabel_kort == "Utsläpp per invånare",region == "Dalarna") %>% .$varde
  ar_sedan_2015 <- as.integer(max(vaxthusgaser_df$ar))-2015
  
  forandring_sedan_2015 <- round(abs(((borjan_varde / utslapp_2015)^(1 / ar_sedan_2015) - 1) * 100),0)
  
  ## Energiproduktion
  gg_energiproduktion <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_energiproduktion_kolada(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  elproduktion_min_ar <- min(elproduktion_df$ar)
  elproduktion_max_ar <- max(elproduktion_df$ar)
  
  elproduktion_vind_min_ar <- format(plyr::round_any(elproduktion_df %>% filter(variabel_kort == "Vindkraft",region == "Dalarna") %>% filter(ar == min(ar)) %>%  .$varde,100),big.mark = " ")
  elproduktion_vind_max_ar <- format(plyr::round_any(elproduktion_df %>% filter(variabel_kort == "Vindkraft",region == "Dalarna") %>% filter(ar == max(ar)) %>%  .$varde,100),big.mark = " ")
  
  elproduktion_andel_min_ar <- round((elproduktion_df %>% filter(variabel_kort == "Vindkraft",region == "Dalarna") %>% filter(ar == min(ar)) %>%  .$varde/elproduktion_df %>% filter(variabel_kort == "Totalt",region == "Dalarna") %>% filter(ar == min(ar)) %>%  .$varde)*100,0)
  elproduktion_andel_max_ar <- round((elproduktion_df %>% filter(variabel_kort == "Vindkraft",region == "Dalarna") %>% filter(ar == max(ar)) %>%  .$varde/elproduktion_df %>% filter(variabel_kort == "Totalt",region == "Dalarna") %>% filter(ar == max(ar)) %>%  .$varde)*100,0)
  
  elproduktion_sol_2021 <- format(plyr::round_any(elproduktion_df %>% filter(variabel_kort == "Solkraft",region == "Dalarna") %>% filter(ar == 2021) %>%  .$varde,100),big.mark = " ")
  elproduktion_sol_max_ar <- format(plyr::round_any(elproduktion_df %>% filter(variabel_kort == "Solkraft",region == "Dalarna") %>% filter(ar == max(ar)) %>%  .$varde,100),big.mark = " ")
  
  solkraft_andel_max_ar <- gsub("\\.",",",round((elproduktion_df %>% filter(variabel_kort == "Solkraft",region == "Dalarna") %>% filter(ar == max(ar)) %>%  .$varde/elproduktion_df %>% filter(variabel_kort == "Totalt",region == "Dalarna") %>% filter(ar == max(ar)) %>%  .$varde)*100,1))
  
  ## Energieffektivitet 
  source(here("Skript","2027","diagram_energieffektivitet_korrekt.R"))
  #source("G:/skript/jon/Rus/diagram_energieffektivitet_korrekt.R")
  gg_energieffektivitet <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    diagram_energieffektivitet(region = "20",
                               output_mapp = output_mapp_figur,
                               returnera_data = TRUE,
                               diag_tid = TRUE,
                               diag_jmf_senaste_ar = TRUE,
                               ggobjektfilnamn_utan_tid = TRUE,
                               spara_figur = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  energieffektivitet_min_ar <- min(energieffektivitet_df$År)
  energieffektivitet_max_ar <- max(energieffektivitet_df$År)
  
  energieffektivitet_forandring_procent <- round((energieffektivitet_df %>% filter(Region == "Dalarna", År == max(År)) %>% .$value/energieffektivitet_df %>% filter(Region == "Dalarna", År == min(År)) %>% .$value-1)*100,0)
  
  ## Självförsörjning av livsmedel och el 
  source(here("Skript","2027","diagram_sjalvforsorjning_korrekt.R"))
  #source("G:/skript/jon/Rus/sjalvforsorjning_claude.R")
  gg_sjalvforsorjning <- diagram_sjalvforsorjning(region_vekt = "20",
                                                  output_mapp = output_mapp_figur,
                                                  diag_livsmedel = TRUE,
                                                  diag_el = TRUE,
                                                  returnera_data = TRUE,
                                                  ggobjektfilnamn_utan_tid = TRUE,
                                                  spara_figur = spara_figurer)
  
  # El
  sjalvforsorjning_el_min_ar <- min(sjalvforsorjning_el_df$ar)
  sjalvforsorjning_el_min_ar_varde <- round(sjalvforsorjning_el_df %>% filter(ar == min(ar)) %>% .$sjalvforsorjning,0)
  sjalvforsorjning_el_max_ar <- max(sjalvforsorjning_el_df$ar)
  sjalvforsorjning_el_max_ar_varde <- round(sjalvforsorjning_el_df %>% filter(ar == max(ar)) %>% .$sjalvforsorjning,0)
  
  ################################################
  ####    Ett konkurrenskraftigt Dalarna     #####
  ################################################
  
  # Invandringsetablering
  gg_etableringstid <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_etablering_diverse_scb(
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      startar = 2013,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  # Diagram 1-2 jämförelse över tid
  etablering_min_ar <- min(etablering$år)
  etablering_max_ar <- max(etablering$år)
  etablering_0_1_min_ar_alla <- round(etablering %>% filter(region == "Dalarna", utbildningsnivå == "samtliga utbildningsnivåer", kön == "män och kvinnor", bakgrundsvariabel == "vistelsetid 0–1 år",år == min(år)) %>% .$Andel_forvarvsarbetande,0)
  etablering_0_1_max_ar_alla <- round(etablering %>% filter(region == "Dalarna", utbildningsnivå == "samtliga utbildningsnivåer", kön == "män och kvinnor", bakgrundsvariabel == "vistelsetid 0–1 år",år == max(år)) %>% .$Andel_forvarvsarbetande,0)
  etablering_10_max_ar_alla <- round(etablering %>% filter(region == "Dalarna", utbildningsnivå == "samtliga utbildningsnivåer", kön == "män och kvinnor", bakgrundsvariabel == "vistelsetid 10– år", år == max(år)) %>% .$Andel_forvarvsarbetande,0)
  etablering_10_max_ar_kvinnor <- gsub("\\.",",",etablering %>% filter(region == "Dalarna", utbildningsnivå == "samtliga utbildningsnivåer", kön == "kvinnor", bakgrundsvariabel == "vistelsetid 10– år",år == max(år)) %>% .$Andel_forvarvsarbetande)
  etablering_10_max_ar_man <- gsub("\\.",",",etablering %>% filter(region == "Dalarna", utbildningsnivå == "samtliga utbildningsnivåer", kön == "män", bakgrundsvariabel == "vistelsetid 10– år",år == max(år)) %>% .$Andel_forvarvsarbetande)
  # Diagram 3 jämförelse mellan län
  etablering_lan_10_hogst_andel_lan <- etablering %>% filter(utbildningsnivå == "samtliga utbildningsnivåer", kön == "män och kvinnor", bakgrundsvariabel == "vistelsetid 10– år",år == max(år)) %>% filter(Andel_forvarvsarbetande == max(Andel_forvarvsarbetande)) %>% .$region
  etablering_lan_10_hogst_andel_varde <- round(etablering %>% filter(utbildningsnivå == "samtliga utbildningsnivåer", kön == "män och kvinnor", bakgrundsvariabel == "vistelsetid 10– år",år == max(år)) %>% filter(Andel_forvarvsarbetande == max(Andel_forvarvsarbetande)) %>% .$Andel_forvarvsarbetande,0)
  etablering_lan_10_lagst_andel_lan <- etablering %>% filter(utbildningsnivå == "samtliga utbildningsnivåer", kön == "män och kvinnor", bakgrundsvariabel == "vistelsetid 10– år",år == max(år)) %>% filter(Andel_forvarvsarbetande == min(Andel_forvarvsarbetande)) %>% .$region
  etablering_lan_10_lagst_andel_varde <- round(etablering %>% filter(utbildningsnivå == "samtliga utbildningsnivåer", kön == "män och kvinnor", bakgrundsvariabel == "vistelsetid 10– år",år == max(år)) %>% filter(Andel_forvarvsarbetande == min(Andel_forvarvsarbetande)) %>% .$Andel_forvarvsarbetande,0)
  
  ## Unga som genomför gymnasiet 
  gg_genomstromning_gym <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_gymn_genomstromning_4ar_prg_skolverket(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  gymnasiet_min_lasar <- genomstromning_gymnasiet_df %>% filter(läsår == min(läsår)) %>% .$läsår
  gymnasiet_max_lasar <- genomstromning_gymnasiet_df %>% filter(läsår == max(läsår)) %>% .$läsår
  
  gymnasiet_min_lasar <- genomstromning_gymnasiet_df %>% filter(läsår == min(läsår)) %>% .$läsår
  gymnasiet_max_lasar <- genomstromning_gymnasiet_df %>% filter(läsår == max(läsår)) %>% .$läsår
  
  gymnasiet_min_lasar_andel <- gsub("\\.",",",genomstromning_gymnasiet_df %>% filter(läsår == min(läsår)) %>% .$andel)
  
  gymnasiet_lagst_avklarat_lasar <- genomstromning_gymnasiet_df %>% filter(andel == min(andel)) %>% .$läsår
  gymnasiet_lagst_avklarat_andel <- genomstromning_gymnasiet_df %>% filter(andel == min(andel)) %>% .$andel
  
  gymnasiet_hogst_avklarat_lasar <- genomstromning_gymnasiet_df %>% filter(andel == max(andel)) %>% .$läsår
  gymnasiet_hogst_avklarat_andel <- gsub("\\.",",",genomstromning_gymnasiet_df %>% filter(andel == max(andel)) %>% .$andel)
  
  ## Fruktsamhet - Används för tillfället inte i diagrammet. Kommentera bort?
  gg_fruktsamhet <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_fruktsamhet_scb(
      region_vekt = c("00","20"),
      diag_facet = TRUE, # diag_fokus_tid som facet-diagram istället för ett per region
      diag_jmf_lan = FALSE, # Skapa diagram för jämförelse mellan valda regioner
      diag_forandring = FALSE, # Skapa diagram för förändringar över tid
      skriv_diagramfil = spara_figurer,
      utmapp = output_mapp_figur,
      #vald_period = "*",
      facet_skala = "fixed",
      returnera_data = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  ## Tillgång till bredband
  gg_bredband <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_bredband_kolada(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  bredband_min_ar <- min(bredband_df$ar)
  bredband_max_ar <- max(bredband_df$ar)
  andel_bredband_min <- round(bredband_df %>% filter(region == "Dalarna",ar == min(ar)) %>% .$varde,0)
  andel_bredband_max <- round(bredband_df %>% filter(region == "Dalarna",ar == max(ar)) %>% .$varde,0)
  andel_bredband_max_riket <- round(bredband_df %>% filter(region == "Riket",ar == max(ar)) %>% .$varde,0)
  
  # Föräldrapenning och VAB
  gg_fp_vab <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_foraldrapenning_vab_forsakringskassan(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      diag_foraldrapenning_mottagare = FALSE,
      diag_foraldrapenning_andel_nettodagar = TRUE,
      diag_foraldrapenning_andel_senaste_ar_lanets_kommuner = FALSE,
      diag_foraldrapenning_antal_nettodagar = FALSE,
      diag_vab_antal_nettodagar = FALSE,
      diag_vab_forandring_nettodagar = FALSE,
      skriv_diagramfil = spara_figurer,
      returnera_data = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  # Förtroende för rättsväsendet 
  gg_fortroende_rattsvasande <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_fortroende_rattsvasende_kolada(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  fortroende_min_ar <- min(fortroende_df$ar)
  fortroende_max_ar <- max(fortroende_df$ar)
  fortroende_min_ar_varde_kvinnor <- round(fortroende_df %>% filter(ar == min(ar),region == "Dalarna",kon == "Kvinnor") %>% .$varde,0)
  fortroende_max_ar_varde_kvinnor <- round(fortroende_df %>% filter(ar == max(ar),region == "Dalarna",kon == "Kvinnor") %>% .$varde,0)
  fortroende_min_ar_varde_man <- round(fortroende_df %>% filter(ar == min(ar),region == "Dalarna",kon == "Män") %>% .$varde,0)
  fortroende_max_ar_varde_man <- round(fortroende_df %>% filter(ar == max(ar),region == "Dalarna",kon == "Män") %>% .$varde,0)
  
  hogst_fortroende_lan_man <- fortroende_df %>% filter(ar == max(ar),kon == "Män") %>% filter(varde == max(varde)) %>% .$region
  hogst_fortroende_lan_kvinnor <- fortroende_df %>% filter(ar == max(ar),kon == "Kvinnor") %>% filter(varde == max(varde)) %>% .$region
  hogst_fortroende_lan_man_varde <- round(fortroende_df %>% filter(ar == max(ar),kon == "Män") %>% filter(varde == max(varde)) %>% .$varde,0)
  hogst_fortroende_lan_kvinnor_varde <- round(fortroende_df %>% filter(ar == max(ar),kon == "Kvinnor") %>% filter(varde == max(varde)) %>% .$varde,0)
  
  lagst_fortroende_lan_man <- fortroende_df %>% filter(ar == max(ar),kon == "Män") %>% filter(varde == min(varde)) %>% .$region
  lagst_fortroende_lan_kvinnor <- fortroende_df %>% filter(ar == max(ar),kon == "Kvinnor") %>% filter(varde == min(varde)) %>% .$region
  lagst_fortroende_lan_man_varde <- round(fortroende_df %>% filter(ar == max(ar),kon == "Män") %>% filter(varde == min(varde)) %>% .$varde,0)
  lagst_fortroende_lan_kvinnor_varde <- round(fortroende_df %>% filter(ar == max(ar),kon == "Kvinnor") %>% filter(varde == min(varde)) %>% .$varde,0)
  
  # Anmälda brott per 100 000 invånare (diverse)
  gg_anmalda_brott <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_brott_hundratusen_kolada(
      region_vekt = "20",
      kpi = c("N07538","U07417","N07546"),
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  
  # Nystartade företag 
  gg_nyst_konk <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_nystartade_konkurser_kolada(
      utmapp = output_mapp_figur,
      skriv_diagramfil = spara_figurer,
      returnera_figur = TRUE,
      returnera_data = TRUE,
      diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
      cont_cod = c("N00999"))
  }, hoppa_over = hoppa_over_felhantering)
  
  nystartade_max_ar <- max(Nystartade %>% filter(substr(year,1,1) != "m") %>% .$year)
  nystartade_kommun_hogst_max_ar <- Nystartade %>% filter(substr(year,1,1) != "m") %>% filter(year == max(year)) %>% filter(nystartade_ftg == max(nystartade_ftg)) %>% .$municipality
  nystartade_kommun_lagst_min_ar <- Nystartade %>% filter(substr(year,1,1) != "m") %>% filter(year == max(year)) %>% filter(nystartade_ftg == min(nystartade_ftg)) %>% .$municipality
  nystartade_kommun_hogst_max_ar_varde <- round(Nystartade %>% filter(substr(year,1,1) != "m") %>% filter(year == max(year)) %>% filter(nystartade_ftg == max(nystartade_ftg)) %>% .$nystartade_ftg,0)
  nystartade_kommun_lagst_min_ar_varde <- round(Nystartade %>% filter(substr(year,1,1) != "m") %>% filter(year == max(year)) %>% filter(nystartade_ftg == min(nystartade_ftg)) %>% .$nystartade_ftg,0)
  
  # Könsfördelning (bransch) - Används inte i rapport för tillfället
  
  gg_antal_forv <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_sysselsatta_andel_scb(
      utmapp = output_mapp_figur,
      returnera_figur = TRUE,
      skriv_diagramfil = spara_figurer,
      diag_lan = FALSE,
      diag_kommun = FALSE,
      #caption = "Källa: BAS i SCB:s öppna statistikdatabas\nBearbetning: Samhällsanalys, Region Dalarna",
      diag_lan_antal = TRUE, # Antal för länet, uppdelat på kvinnor och män
      returnera_data = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  forvarvsarbetande_bygg_andel <- antal_forvarvsarbetande_bransch %>% filter(bransch=="Bygg") %>% pivot_wider(names_from = kön, values_from = Antal) %>%  mutate(andel= (kvinnor/(män+kvinnor))*100) %>% .$andel %>% round(0)
  forvarvsarbetande_vard_andel <- antal_forvarvsarbetande_bransch %>% filter(bransch=="Vård och omsorg") %>% pivot_wider(names_from = kön, values_from = Antal) %>%  mutate(andel= (kvinnor/(män+kvinnor))*100) %>% .$andel %>% round(0)
  
  
  #########################################
  ####    Ett sammanhållet Dalarna     ####
  #########################################
  
  # Gini-koefficienten
  gg_gini <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_gini_scb(
      region_vekt = c("00","20"),
      region_vekt_linje = c("00","20"),
      diag_tidsserie = TRUE,
      diag_jmfr_senastear = FALSE,
      skriv_diagramfil = spara_figurer,
      utmapp = output_mapp_figur,
      returnera_data = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  gini_min_ar <- min(gini_df$år)
  gini_max_ar <- max(gini_df$år)
  
  # Låg ekonomisk standard 
  source(here("Skript","2027","diag_lag_ekonomisk_standard_korrekt.R"))
  #source("G:/skript/jon/Rus/diag_lag_ekonomisk_standard_korrekt.R")
  gg_lag_ek_standard <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    diag_lag_ek_standard(region = "20", # Enbart ett i taget.
                         diag_alla_lan = TRUE, # Skapar ett diagram där länen jämförs
                         diag_tidsserie = TRUE,
                         diagram_capt = " Källa: SCB, bearbetning av Samhällsanalys, Region Dalarna\nDiagramförklaring: Låg ekonomisk standard avser andelen personer som lever i hushåll\nvars ekonomiska standard är mindre än 60 procent av medianvärdet för riket.",
                         skriv_diagrambildfil = spara_figurer,
                         output_mapp = output_mapp_figur,
                         returnera_data_rmarkdown = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  min_ar_lag_ek <- min(lag_ek_standard_df$år)
  max_ar_lag_ek <- max(lag_ek_standard_df$år)
  lag_ek_standard_df_dalarna_min_ar <- lag_ek_standard_df %>% filter(region == "Dalarna", år == min(år)) %>% .$`Låg ekonomisk standard, procent`
  lag_ek_standard_df_dalarna_max_ar <- lag_ek_standard_df %>% filter(region == "Dalarna", år == max(år)) %>% .$`Låg ekonomisk standard, procent`
  lag_ek_standard_df_dalarna_2019 <- lag_ek_standard_df %>% filter(region == "Dalarna", år == 2019) %>% .$`Låg ekonomisk standard, procent`
  
  # Medellivslängd
  gg_aterstaende_medellivslangd <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_aterstaende_medellivslangd_utbniva_lan_scb(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  # Tillit
  source(here("Skript","diagram_tillit.R"))
  gg_tillit <- diagram_tillit(region = "20",
                              output_mapp = output_mapp_figur,
                              returnera_data = TRUE,
                              spara_figur = spara_figurer)
  
  tillit_min_period <- deltagande_df %>% filter(Sociala_relationer == "Svårt att lita på andra") %>% .$År %>% min()
  tillit_max_period <- deltagande_df %>% filter(Sociala_relationer == "Svårt att lita på andra") %>% .$År %>% max()
  
  
  tillit_min_period_varde <- gsub("\\.",",",round(deltagande_df %>% filter(Sociala_relationer == "Svårt att lita på andra",År == min(År),Kön == "Totalt") %>% .$Andel,0))
  tillit_max_period_varde <- gsub("\\.",",",round(deltagande_df %>% filter(Sociala_relationer == "Svårt att lita på andra",År == max(År),Kön == "Totalt") %>% .$Andel,0))
  
  tillit_senaste_ar <- deltagande_df %>% filter(Sociala_relationer == "Svårt att lita på andra",Kön == "Totalt") %>% last() %>% .$År %>% substr(6,9)
  
  lagt_soc_deltagande_senaste_ar <- deltagande_df %>% filter(Sociala_relationer == "Lågt socialt deltagande",Kön == "Totalt") %>% last() %>% .$År %>% substr(6,9)
  lagt_soc_deltagande_senaste_ar_varde <- round(last(deltagande_df %>% filter(Sociala_relationer == "Lågt socialt deltagande",Kön == "Totalt") %>% .$Andel),0)
  
  gg_inkomst <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_inkomst_scb(
      region_vekt = "20", # Enbart ett i taget. går även att välja kommuner, men då genereras inget kommundiagram
      utmapp = output_mapp_figur,                                  # mapp där diagram ska sparas, NA = sparas ingen fil
      inkomst_typ = "Medianinkomst, tkr", # Finns "Medianinkomst, tkr", "Medelinkomst, tkr". Max 1 åt gången
      diag_tid = TRUE,
      diag_linje = TRUE,
      diag_kommun = FALSE,
      skriv_diagramfil = spara_figurer,                           # TRUE om diagram ska skrivas till fil, FALSE om diagram inte ska skrivas till fil
      alder_klartext = c("20–64 år"),			 #  Finns: "20+ år", "20-64 år", "20-65 år", "65+ år", "66+ år". OBS!! Funkar ej med "*"
      returnera_data = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  inkomst_max_ar <- max(forvarvsinkomst_df$år)
  
  # Län 20-64 år
  medianinkomst_man_max_20_64 <- round(forvarvsinkomst_df %>% filter(region == "Dalarna", år == max(år),kön == "män",ålder == "20–64 år") %>% .$`Medianinkomst, tkr`,0)
  medianinkomst_kvinna_max_20_64 <- round(forvarvsinkomst_df %>% filter(region == "Dalarna", år == max(år),kön == "kvinnor",ålder == "20–64 år") %>% .$`Medianinkomst, tkr`,0)
  medianinkomst_man_forandring_20_64 <- round((forvarvsinkomst_df %>% filter(region == "Dalarna", år == max(år),kön == "män",ålder == "20–64 år") %>% .$`Medianinkomst, tkr`/forvarvsinkomst_df %>% filter(region == "Dalarna", år == min(år),kön == "män",ålder == "20–64 år") %>% .$`Medianinkomst, tkr`-1)*100,0)
  medianinkomst_kvinna_forandring_20_64 <- round((forvarvsinkomst_df %>% filter(region == "Dalarna", år == max(år),kön == "kvinnor",ålder == "20–64 år") %>% .$`Medianinkomst, tkr`/forvarvsinkomst_df %>% filter(region == "Dalarna", år == min(år),kön == "kvinnor",ålder == "20–64 år") %>% .$`Medianinkomst, tkr`-1)*100,0)
  
  # Nya diagram 2026-03-11
  # Ohälsotal - från kvinnor och män
  # Sjukpenningtal och ohälsotal 
  gg_ohalsotal_sjp <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_ohalsotal_sjukpenningtal_forsakringskassan(
      region_vekt = "20",
      diag_ohalsotal = TRUE,
      diag_sjukpenningtal = FALSE,
      utmapp = output_mapp_figur,
      skriv_diagramfil = spara_figurer,
      returnera_data = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  ohalsotal_hogst_kommun_man <- ohalsotal_df %>% filter(region != "Samtliga kommuner", kön == "Män", år == max(.$år)) %>% filter(Ohälsotalet_medel == max(.$Ohälsotalet_medel)) %>% .$region %>% glue_collapse(sep = ", ", last = " och ") 
  ohalsotal_lagst_kommun_man <- ohalsotal_df %>% filter(region != "Samtliga kommuner", kön == "Män", år == max(.$år)) %>% filter(Ohälsotalet_medel == min(.$Ohälsotalet_medel)) %>% .$region %>% glue_collapse(sep = ", ", last = " och ")
  ohalsotal_hogst_kommun_kvinna <- ohalsotal_df %>% filter(region != "Samtliga kommuner", kön == "Kvinnor", år == max(.$år)) %>% filter(Ohälsotalet_medel == max(.$Ohälsotalet_medel)) %>% .$region %>% glue_collapse(sep = ", ", last = " och ")
  ohalsotal_lagst_kommun_kvinna <- ohalsotal_df %>% filter(region != "Samtliga kommuner", kön == "Kvinnor", år == max(.$år)) %>% filter(Ohälsotalet_medel == min(.$Ohälsotalet_medel)) %>% .$region %>% glue_collapse(sep = ", ", last = " och ")
  
  # Befolkningsutveckling per komponent
  gg_befutv_per_komponent_ar_scb <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_befutv_per_komponent_ar_scb(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      skriv_diagramfil = spara_figurer,
      x_axis_visa_var_xe_etikett = 2,
      returnera_data = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  # Utbildningsnivå 85 - senaste år och jämförelse mellan länen för senaste år.
  gg_utbniva_85 <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_utbniva_tidserie_och_lansjmfr_scb(
      region_vekt = c("20"),
      utmapp = output_mapp_figur,
      diagram_capt = "Källa: SCB:s öppna statistikdatabas.\nBearbetning: Samhällsanalys, Region Dalarna",
      skriv_diagramfil = spara_figurer,
      diag_hogutb_over_tid = TRUE,
      diag_lagutb_over_tid = FALSE,
      diag_andel_alla_utbnivaer = FALSE,
      diag_andel_utbniva_jmfr_lan = FALSE,
      vald_utb_niva = "hogutb")
  }, hoppa_over = hoppa_over_felhantering)
  
  # Utbildningsnivå, senaste år, flera kategorier
  source("https://raw.githubusercontent.com/Region-Dalarna/kvinnor_man_i_Dalarna/refs/heads/main/Skript/diagram_utb_niva_senaste_ar_korrekt.R")
  gg_utb_niva_senaste <- diag_utbniva_senaste(region_vekt = "20", 
                                              output_mapp = output_mapp_figur,
                                              spara_figur = spara_figurer,
                                              returnera_data = TRUE)
  
  # Förvärvsarbetande från 1990 till senaste år. Både antal och förändring (från första till sista)
  gg_forv_90 <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_forvarvsarbetande_90_scb(
      utmapp = output_mapp_figur,
      skriv_diagramfil = spara_figurer,
      diag_antal = TRUE,
      diag_forandring = FALSE,
      returnera_figur = TRUE,
      returnera_data = TRUE,
      diag_fargvekt = rddiagram::diagramfarger("rus_sex"))
  }, hoppa_over = hoppa_over_felhantering)
  
  # Nya diagram 2026-03-13
  # HLV - självskattad hälsa
  source(here("Skript","diagram_hlv_sjalvskattad_halsa.R"))
  gg_hlv_sjalvskattad <- diagram_hlv_sjalvskattad_halsa(output_mapp = output_mapp_figur,
                                                        returnera_data = TRUE,
                                                        spara_figur = spara_figurer)
  
  # Våldsbrott per 100 000 invånare C:/Users/frkjon/Projekt/uppfoljning_dalastrategin/Skript/diagram_valdsbrott_hundratusen.R
  gg_valdsbrott_hundratusen <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_valdsbrott_hundratusen_kolada(
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  gg_sjukdomar_hundratusen <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_sjukdomar_hundratusen_kolada(
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  gg_sjukdomar_andel <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_sjukdomar_andel_kolada(
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  source(here("Skript","diagram_radsla.R"))
  gg_radsla <- diagram_radsla(output_mapp = output_mapp_figur,
                              returnera_data = TRUE,
                              spara_figur = spara_figurer)
  
  
  
  # G:\skript\projekt\uppfoljning_rus
  source("G:/skript/projekt/uppfoljning_rus/diagram_rus_uppfoljning_lupp.R")
  lupp_diagram_lista <- diag_rus_lupp()
  
  
  #export_diagram_lista <- readRDS("G:/skript/projekt/rus/ggobj_export_rusuppfoljning.rds")
  source("G:/skript/projekt/uppfoljning_rus/export_gastnatter.R")
  export_diagram_lista <- diag_export_gastnatter()
  
  #export_diagram_lista <- readRDS("G:/Samhällsanalys/Projekt och uppdrag/RUS/uppfoljning_webbrapport_data/ggobj_export_rusuppfoljning.rds")
  
  #bidragsmottagare_diagram <- readRDS("G:/skript/projekt/rus/ggobj_helarsekvivalenter_rusuppfoljning.rds") 
  # Kolla upp. Ser lite skum ut.
  bidragsmottagare_diagram <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_helarsekvivalenter_scb(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  
  # Nya diagram 2026-03-25
  # Valdeltagande - Har en ny på g
  source(here("Skript","2027","diagram_valdeltagande_korrekt.R"))
  #source("G:/skript/jon/Rus/diagram_valdeltagande_korrekt.R")
  gg_valdeltagande <- diagram_valdeltagande(output_mapp = output_mapp_figur,
                                            returnera_data = TRUE,
                                            diag_EU = FALSE,
                                            spara_figur = spara_figurer)
  
  # Jämförelse av andel elever i kulturskola, senaste år - Inte migrerad ännu
  source(here("Skript","diagram_kulturskola.R")) 
  gg_kulturskola <- diagram_kulturskola(region_vekt = "20",
                                        output_mapp = output_mapp_figur,
                                        returnera_data = TRUE,
                                        ggobjektfilnamn_utan_tid = TRUE,
                                        spara_figur = spara_figurer)
  
  # BRP per sysselsatt - Har en ny på g. Dock tveksamt om den skall användas
  source(here("Skript","2027","diagram_brp_korrekt.R"))
  # source("G:/skript/jon/Rus/diagram_brp_rus.R")
  gg_brp_per_sysselsatt <- diagram_brp_sysselsatt(region_vekt = "20",
                                                  output_mapp = output_mapp_figur,
                                                  returnera_data = TRUE,
                                                  ggobjektfilnamn_utan_tid = TRUE,
                                                  spara_figur = spara_figurer)
  
  # BRP service/vård
  gg_service_vard <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {
    rddiagramkatalog::diag_service_vard_kolada(
      region_vekt = "20",
      utmapp = output_mapp_figur,
      returnera_data = TRUE,
      ggobjektfilnamn_utan_tid = TRUE,
      skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  # Andel låntagare bibliotek - Ej migrerad
  source(here("Skript","diagram_andel_lantagare_bibl.R"))
  gg_lantagare_bibl <- diagram_bibliotek_lantagare(region_vekt = "20",
                                                   output_mapp = output_mapp_figur,
                                                   returnera_data = TRUE,
                                                   ggobjektfilnamn_utan_tid = TRUE,
                                                   spara_figur = spara_figurer)
  
  
  save.image(file = "G:/skript/projekt/environments/uppfoljning_dalastrategin.RData")
  
  end_time <- Sys.time()
  elapsed_time <- as.numeric(difftime(end_time, start_time, units = "secs"))
  cat(sprintf("Hämtning av data klar: Det tog %.2f sekunder.", elapsed_time))
  cat("\n\n")
  
  
}else{
  load("G:/skript/projekt/environments/uppfoljning_dalastrategin.RData")
}