
berakna_valdeltagande_EU = function(region = "20", # Funkar enbart på länsnivå
                                    outputmapp = NA,
                                    filnamn = "valdeltagande_EU.csv",
                                    returnera_data = FALSE){ 
  
  
  # ===========================================================================================================
  # Skript som beräknar valdeltagande på länsnivå för EU-val (samtliga val). Inte könsuppdelat
  # Vill man istället ha på kommun eller riksnivå, använd:
  # source("https://raw.githubusercontent.com/Region-Dalarna/hamta_data/main/hamta_valdeltagande_EU_region_tid_scb.R") 
  # Skapat av Jon Frank, 2024-03-06
  # Uppdaterat med nya versioner av PXweb 2026-12-04
  # ===========================================================================================================
  
  #source("https://raw.githubusercontent.com/Region-Dalarna/funktioner/main/func_API.R")
  
  if (!require("pacman")) install.packages("pacman")
  pacman::p_load(tidyverse,
                 readxl)
  
  #source("https://raw.githubusercontent.com/Region-Dalarna/hamta_data/main/hamta_valdeltagande_EU_region_tid_scb.R") 
  #source("https://raw.githubusercontent.com/Region-Dalarna/hamta_data/main/hamta_rostberattigade_EU_region_medborgarskap_tid_scb.R")
  
  # Hämtar data
  # valdeltagande_EU = hamta_valdeltagande_EU_region_tid_scb(region_vekt = hamtakommuner(region,tamedriket = FALSE,tamedlan = FALSE)) %>% 
  #   rename(valdeltagande = `Valdeltagande i Europaparlamentsval, procent`)
  
  # Finns här: https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__ME__ME0109__ME0109A/ME0109T07/
  # Valdeltagande i Europaparlamentsval efter region, andelar. Valår 1995-2024
  valdeltagande_EU <- pxweb2r::pxweb2_get_data(
    table = "TAB2791",
    query = list(
      Region = rdverktyg::hamtakommuner(region,tamedriket = FALSE,tamedlan = FALSE),
      ContentsCode = "*",
      Tid = "*"
    )) |> 
    rename(regionkoder = region_kod,
           valdeltagande = value) |> 
    select(-tabellinnehåll)
  
  # rostberattigade_EU = hamta_rostberattigade_EU_region_medborgarskap_tid_scb(region_vekt = hamtakommuner(region,tamedriket = FALSE,tamedlan = FALSE)) %>%  
  #   group_by(regionkoder,region,valår) %>% 
  #   summarize(rostberattigade = sum(Antal, na.rm = TRUE)) %>% 
  #   ungroup()
  
  # Finns här: https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__ME__ME0109__ME0109B/EUmed/
  # Europaparlamentsval – röstberättigade efter region och medborgarskap. Valår 1995-2024
  rostberattigade_EU <-  pxweb2r::pxweb2_get_data(
    table = "TAB1034",
   query = list(
      Region = rdverktyg::hamtakommuner(region,tamedriket = FALSE,tamedlan = FALSE),
      Medborgarskap = "*",
      ContentsCode = "*",
      Tid = "*"
    )) |>
    rename(regionkoder = region_kod) |>
    group_by(regionkoder,region,valår) %>%
    summarize(rostberattigade = sum(value, na.rm = TRUE)) %>%
    ungroup()
  
  valdeltagande_lan = left_join(valdeltagande_EU,rostberattigade_EU, by = c("regionkoder","region","valår")) %>% 
    mutate(antal_rostande = round(rostberattigade * valdeltagande/100,0)) %>% 
    group_by(valår) %>% 
    summarize(rostberattigade = sum(rostberattigade, na.rm = TRUE),
              antal_rostande = sum(antal_rostande, na.rm = TRUE)) %>% 
    mutate(valdeltagande = round(antal_rostande/rostberattigade*100,1)) %>% 
    ungroup()
  
  # Sparar till Excel om användaren vill det
  if (!is.na(outputmapp) & !is.na(filnamn)) write.csv(valdeltagande_lan, paste0(outputmapp,filnamn), fileEncoding="UTF-8", row.names = FALSE)
  
  # Data returneras som en DF om användaren vill det
  if(returnera_data == TRUE) return(valdeltagande_lan)
}
