diagram_energieffektivitet <- function(region_vekt = "20",
                                       output_mapp = "G:/Samhällsanalys/Statistik/Näringsliv/basfakta/",
                                       returnera_data = FALSE,
                                       diag_tid = TRUE,
                                       diag_jmf_senaste_ar = TRUE,
                                       ggobjektfilnamn_utan_tid = TRUE,
                                       spara_figur = FALSE){
  
  # ===========================================================================================================
  # Tar fram två diagram för energieffektivitet, ett över tid för valt län och ett för alla län för senaste året
  # Enbart på länsnivå då BRP inte finns på lägre nivå
  # Notera att data för utsläpp från SCB inte längre uppdateras (sista år 2022).
  # För mer info, se https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__MI__MI1301__MI1301B/UtslappLan/
  # ===========================================================================================================
  
  if (!require("pacman")) install.packages("pacman")
  pacman::p_load(tidyverse)
  
  if (!requireNamespace("rddiagram", quietly = TRUE)) {
    remotes::install_github("Region-Dalarna/rdpaket", subdir = "packages/rddiagram")
  }
  if (!requireNamespace("rdverktyg", quietly = TRUE)) {
    remotes::install_github("Region-Dalarna/rdpaket", subdir = "packages/rdverktyg")
  }
  if (!requireNamespace("pxweb2r", quietly = TRUE)) remotes::install_github("FaluPeppe/pxweb2r")
  
  
  gg_list <- list()
  
  vald_region <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(region_vekt)$region)
  
  # Källa till data: https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__NR__NR0105__NR0105A/NR0105ENS2010T01A/
  brp <- pxweb2r::pxweb2_get_data(
    table = "TAB3138",
    query = list(
      Region = rdverktyg::hamtaAllaLan(tamedriket = FALSE),
      ContentsCode = "BRP, löpande priser, mnkr",
      Tid = "*"
    )) |> select(-region_kod,-tabellinnehåll) |> 
    rename(BRP = value,
           År = år,
           Region = region) 
  
  ########################
  ### Data för utsläpp ###
  ########################

  # Källa till data: https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__MI__MI1301__MI1301B/UtslappLan/
  # Utsläpp till luft efter region (län, NUTS3), näringsgren SNI 2007 och ämne. År 2008-2022. UPPDATERAS INTE LÄNGRE (SCB har inte data)
  utslapp <- pxweb2r::pxweb2_get_data(
    table = "TAB4637",
    query = list(
      Region = rdverktyg::hamtaAllaLan(tamedriket = FALSE),
      SNI2007 = c("A01-F43","G45-T98"),
      AmneMiljo = "GHG",
      ContentsCode = "0000015P",
      Tid = "*"
    )) |> rename(Ämne = value)
  
  ### Slår ihop utsläppen för varje år och region
  utslapp <-  utslapp %>% 
    group_by(region, år) %>% 
    summarise(Ämne = sum(Ämne)) %>% 
    ungroup() %>% 
    rename(Region = region, År = år, Utsläpp = Ämne)
  
  ### Slår ihop utsläpp och brp
  energieffektivitet <- merge(utslapp, brp, by=c("Region", "År"))
  
  ### Räkna ut energieffektiviteten och pivotera data
  energieffektivitet <- energieffektivitet %>% 
    mutate(effektivitet = BRP/Utsläpp) %>% 
    select(Region,År,effektivitet) %>% 
    pivot_longer(cols=3,names_to = "variabel",values_to = "value") %>% 
    mutate(Region = rdverktyg::skapa_kortnamn_lan(Region,byt_ut_riket_mot_sverige = TRUE))
  
  if(returnera_data == TRUE){
    assign("energieffektivitet_df", energieffektivitet, envir = .GlobalEnv)
  }
  
  ## Dalarna över tid
  
  if(diag_tid == TRUE){
    
    diagram_titel <- paste0("Energieffektivitet i ",vald_region)
    diagramfilnamn <- glue("energieffektivitet_{vald_region}_ar_{first(energieffektivitet$År)}_{last(energieffektivitet$År)}.png")
    diagram_capt = "Källa: SCB\nBearbetning: Samhällsanalys, Region Dalarna"
    
    gg_obj <- rddiagram::SkapaStapelDiagram(skickad_df = energieffektivitet %>% 
                                   filter(Region == vald_region),
                                 skickad_x_var = "År",
                                 skickad_y_var = "value",
                                 diagram_titel = diagram_titel,
                                 output_mapp = output_mapp,
                                 filnamn_diagram = diagramfilnamn,
                                 diagram_capt = diagram_capt,
                                 stodlinjer_avrunda_fem = TRUE,
                                 x_axis_lutning = 0,
                                 manual_y_axis_title = "BRP per ton utsläpp av CO2 (tusental)",
                                 manual_color = rddiagram::diagramfarger("rus_sex"),
                                 skriv_till_diagramfil = spara_figur)
    
    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn %>% str_remove(".png")
    
    # ta bort tidsbestämning (tex. år) ur objektsnamnet, för användning i tex r-markdownrapporter
    if (ggobjektfilnamn_utan_tid) {
      names(gg_list)[[length(gg_list)]] <-  sub("_ar.*", "", diagramfilnamn)
    }
    
  }
  
  # Alla län för senaste år
  if(diag_jmf_senaste_ar == TRUE){
    
    diagram_titel = paste0("Energieffektivitet i Sverige år ", max(energieffektivitet$År))
    diagramfilnamn = paste0("energieffektivitet_alla_lan.png")
    diagramfilnamn <- glue("energieffektivitet_alla_lan_ar_{last(energieffektivitet$År)}.png")
    
    diagram_capt = "Källa: SCB\nBearbetning: Samhällsanalys, Region Dalarna"
    
    gg_obj <- rddiagram::SkapaStapelDiagram(skickad_df = energieffektivitet  %>% 
                                   filter(År == max(År)) %>%
                                   mutate(fokus = ifelse(Region == vald_region, "1", "0" )),
                                 skickad_x_var = "Region",
                                 skickad_y_var = "value",
                                 diagram_titel = diagram_titel,
                                 output_mapp = output_mapp,
                                 filnamn_diagram = diagramfilnamn,
                                 diagram_capt = diagram_capt,
                                 x_axis_sort_value = TRUE,
                                 stodlinjer_avrunda_fem = TRUE,
                                 manual_x_axis_text_hjust = 1,
                                 manual_x_axis_text_vjust = 1,
                                 x_axis_lutning = 45,
                                 x_var_fokus="fokus",
                                 manual_y_axis_title = "BRP per ton utsläpp av CO2 (tusental)",
                                 manual_color = rddiagram::diagramfarger("rus_tva_fokus"),
                                 skriv_till_diagramfil = spara_figur)
    
    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn %>% str_remove(".png")
    
    # ta bort tidsbestämning (tex. år) ur objektsnamnet, för användning i tex r-markdownrapporter
    if (ggobjektfilnamn_utan_tid) {
      names(gg_list)[[length(gg_list)]] <-  sub("_ar.*", "", diagramfilnamn)
    }
  }
  
  return(gg_list)

}
