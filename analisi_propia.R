# ==============================================================================
# PAC3 · Anàlisi pròpia sobre hotel_bookings.csv
# Miquel Farràs Busquets
# ------------------------------------------------------------------------------
# Complementa el notebook hotel_bookings.R. Aplica la mateixa neteja, respon les
# preguntes inicials, contrasta les troballes i exporta les dades agregades que
# fa servir la visualització web (docs/data/*.json).
#
# Executar des de la carpeta PAC3:  Rscript analisi_propia.R
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. PREGUNTES INICIALS I HIPÒTESIS (formulades abans d'explorar)
# ------------------------------------------------------------------------------
# P1. Les reserves amb dipòsit no reemborsable es cancel·len menys que la resta?
#     H1: Sí, molt menys. Si el client perd els diners, s'ho pensarà dues vegades.
#
# P2. Les reserves fetes amb molta antelació es cancel·len més?
#     H2: Sí. Com més temps hi ha fins a l'arribada, més oportunitats de canviar
#         de plans.
#
# P3. Els clients residents a Portugal cancel·len més que els internacionals?
#     H3: Sí, perquè una reserva propera és més fàcil de reprogramar, mentre que
#         un viatge internacional sol anar lligat a vols ja pagats.
#
# P4. (Secundària) El resort de l'Algarve és més car que l'hotel de Lisboa?
#     H4: Només a l'estiu; la resta de l'any l'hotel urbà serà més car.

suppressPackageStartupMessages({
  library(tidyverse)
  library(jsonlite)
})

# ------------------------------------------------------------------------------
# 1. CÀRREGA I NETEJA (mateixos criteris que el notebook)
# ------------------------------------------------------------------------------
x <- read.csv("hotel_bookings.csv", stringsAsFactors = FALSE)
x$children[is.na(x$children)] <- 0
x <- x %>%
  filter(adults < 5, children < 5, babies < 5,
         adr > 0, adr < 1000,
         stays_in_week_nights + stays_in_weekend_nights > 0) %>%
  mutate(
    arribada   = as.Date(paste(arrival_date_year, arrival_date_month,
                               arrival_date_day_of_month), "%Y %B %d"),
    data_estat = as.Date(reservation_status_date),
    portugal   = country == "PRT"
  )
nrow(x)              # 117.426 reserves
mean(x$is_canceled)  # 37,5 % cancel·lades

# ------------------------------------------------------------------------------
# 2. P1: CANCEL·LACIÓ SEGONS TIPUS DE DIPÒSIT
# ------------------------------------------------------------------------------
dip <- x %>% group_by(deposit_type) %>%
  summarise(n = n(), cancel = mean(is_canceled), lead = median(lead_time))
dip
# RESULTAT: Non Refund 99,4 % cancel·lades vs No Deposit 28,7 %.
# H1 REFUTADA, i de manera tan extrema que no sembla una conducta de client.

ggplot(dip, aes(x = reorder(deposit_type, cancel), y = cancel)) +
  geom_col(fill = "steelblue") + coord_flip() +
  scale_y_continuous(labels = scales::percent) + theme_minimal() +
  labs(title = "Taxa de cancel·lació per tipus de dipòsit", x = NULL, y = NULL)

# Qui fa aquestes reserves? Perfil No Deposit vs Non Refund
perfil <- x %>% filter(deposit_type != "Refundable") %>%
  group_by(deposit_type) %>%
  summarise(
    portugal      = mean(portugal),
    city_hotel    = mean(hotel == "City Hotel"),
    grups_agencia = mean(market_segment %in% c("Groups", "Offline TA/TO")),
    peticions     = mean(total_of_special_requests > 0),
    duplicades    = mean(duplicated(pick(everything())))
  )
perfil
# Les no reemborsables són gairebé totes residents a Portugal (97 %), del City
# Hotel (88 %), venudes per grups o agències offline (97 %) i sense cap petició
# especial (0,2 %). El 93 % són files idèntiques a una altra.

# Contrast: es cancel·len una a una o en bloc?
# Defineixo un "bloc" com >= 10 cancel·lacions idèntiques en hotel, agència,
# data d'arribada i data de cancel·lació.
x <- x %>%
  group_by(hotel, agent, arribada, data_estat, is_canceled) %>%
  mutate(mida_grup = n()) %>% ungroup() %>%
  mutate(en_bloc = is_canceled == 1 & mida_grup >= 10)

x %>% filter(is_canceled == 1) %>% group_by(deposit_type) %>%
  summarise(cancel = n(), en_bloc = mean(en_bloc))
# Non Refund: 97 % de les cancel·lacions arriben en bloc; No Deposit: 12 %.
# Fins a 180 reserves cancel·lades el mateix dia per la mateixa agència.

# Pes sobre el total: un terç de totes les cancel·lacions són Non Refund.
sum(x$is_canceled == 1 & x$deposit_type == "Non Refund") / sum(x$is_canceled)

# ------------------------------------------------------------------------------
# 3. P2: ANTELACIÓ I CANCEL·LACIÓ (aïllant l'efecte Non Refund)
# ------------------------------------------------------------------------------
# Les Non Refund tenen una antelació mediana de 183 dies (vs 58): si no les
# separem, inflen artificialment la relació antelació-cancel·lació.
trams <- c(-1, 7, 30, 60, 90, 120, 180, 270, 365)
etiq  <- c("0-7", "8-30", "31-60", "61-90", "91-120", "121-180", "181-270", "271-365")
antel <- x %>% filter(lead_time <= 365) %>%
  mutate(tram = cut(lead_time, trams, labels = etiq),
         grup = ifelse(deposit_type == "Non Refund", "Non Refund", "Resta")) %>%
  group_by(grup, hotel, tram) %>%
  summarise(n = n(), cancel = sum(is_canceled), .groups = "drop")

antel %>% filter(grup == "Resta") %>% group_by(tram) %>%
  summarise(taxa = sum(cancel) / sum(n))
# H2 CONFIRMADA (amb matisos): de 9 % (<= 1 setmana) a 45 % (9-12 mesos), però
# el gran salt és la primera setmana-mes; després creix lentament.

ggplot(antel %>% filter(grup == "Resta"),
       aes(tram, cancel / n, colour = hotel, group = hotel)) +
  geom_line() + geom_point() + theme_minimal() +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Cancel·lació per antelació (sense Non Refund)", x = "Dies d'antelació", y = NULL)

# ------------------------------------------------------------------------------
# 4. P3: PORTUGAL VS INTERNACIONAL
# ------------------------------------------------------------------------------
x %>% group_by(deposit_type != "Non Refund", portugal) %>%
  summarise(n = n(), cancel = mean(is_canceled), .groups = "drop")
x %>% filter(deposit_type == "No Deposit") %>%
  group_by(market_segment, portugal) %>%
  summarise(n = n(), cancel = mean(is_canceled), .groups = "drop") %>% filter(n > 500)
# H3 MATISADA: la diferència (40 % vs 23 % sense dipòsit) es concentra a Groups
# i Offline TA/TO (58 % vs 2 %, 46 % vs 1 %): és el mateix fenomen de blocs
# d'agències portugueses, no una conducta diferent dels clients individuals.
# A Online TA la diferència és molt menor (46 % vs 34 %).

# ------------------------------------------------------------------------------
# 5. SENYALS DE COMPROMÍS DEL CLIENT (troballa que surt durant l'exploració)
# ------------------------------------------------------------------------------
nd <- x %>% filter(deposit_type == "No Deposit")
senyal <- function(cond, nom) {
  nd %>% mutate(s = cond) %>% group_by(s) %>%
    summarise(n = n(), taxa = mean(is_canceled)) %>% mutate(senyal = nom)
}
senyals <- bind_rows(
  senyal(nd$total_of_special_requests > 0,  "peticions"),
  senyal(nd$is_repeated_guest == 1,         "repetidor"),
  senyal(nd$booking_changes > 0,            "canvis"),
  senyal(nd$previous_cancellations > 0,     "cancel_previa")
)
senyals
# Contrast de confusió: les peticions especials es fan sobretot online.
# L'efecte es manté dins de cada canal (Online TA 55 % -> 26 %; resta 23 % -> 9 %).
nd %>% group_by(online = market_segment == "Online TA",
                peticio = total_of_special_requests > 0) %>%
  summarise(n = n(), cancel = mean(is_canceled), .groups = "drop")
# Nota: required_car_parking_spaces s'ha descartat perquè té 0 % de
# cancel·lació, probablement perquè només s'assigna en fer el check-in
# (fuita d'informació posterior a la reserva).

# ------------------------------------------------------------------------------
# 6. P4: PREU (troballa descartada per a la història)
# ------------------------------------------------------------------------------
x %>% filter(is_canceled == 0) %>% group_by(hotel, arrival_date_month) %>%
  summarise(adr = median(adr), .groups = "drop") %>%
  pivot_wider(names_from = hotel, values_from = adr)
# H4 CONFIRMADA: el resort va de 47 € (gener) a 180 € (agost); el City Hotel es
# mou entre 79 € i 119 €. És un patró conegut i previsible, poc sorprenent.

# ------------------------------------------------------------------------------
# 7. TAULA DE TROBALLES
# ------------------------------------------------------------------------------
# | Possible troballa | Evidència | Limitacions / interpretacions alternatives | Decisió i justificació |
# |---|---|---|---|
# | T1. Les reserves "no reemborsables" es cancel·len el 99,4 % de les vegades, i són 1/3 de totes les cancel·lacions | Taxa per deposit_type; perfil (97 % Portugal, 88 % City, 97 % grups/agència, 0,2 % peticions, 93 % files duplicades); 97 % de les cancel·lacions en blocs de >= 10 reserves idèntiques (fins a 180) | No sabem el motiu real: pot ser l'alliberament de bloquejos de places (allotments) d'agències, una manera de registrar-les del sistema o un error de codificació de deposit_type. Només dos hotels i un període (2015-2017) | ESCOLLIDA com a eix de la història: contradiu la hipòtesi inicial, té evidència múltiple i convergent i canvia com cal llegir totes les altres xifres de cancel·lació |
# | T2. Com més antelació, més cancel·lació, fins i tot sense les Non Refund | Taxa per trams d'antelació: 9 % (<= 7 dies) -> 45 % (271-365 dies); es manté als dos hotels | Correlació, no causalitat; antelació llarga es correlaciona amb canal i temporada | INCLOSA com a segona part: és el que queda quan apartem l'artefacte i és útil per a la gestió |
# | T3. Els residents a Portugal cancel·len més | 40 % vs 23 % sense dipòsit | La diferència desapareix gairebé fora de Groups i Offline TA/TO: és el mateix fenomen de blocs | INTEGRADA dins T1 (no és una troballa independent) |
# | T4. Les peticions especials i ser client repetidor redueixen la cancel·lació | 39 % vs 22 % (City), es manté dins de cada canal | Pot ser que el client compromès faci peticions i no a l'inrevés | DESCARTADA per a la història: és secundària i allargaria la narrativa sense reforçar la idea principal |
# | T5. El resort és molt més estacional en preu | ADR mediana mensual | Previsible; poc rellevant per a la pregunta de cancel·lacions | DESCARTADA per a la història |

# ------------------------------------------------------------------------------
# 8. EXPORTACIÓ PER A LA VISUALITZACIÓ WEB
# ------------------------------------------------------------------------------
dir.create("docs/data", recursive = TRUE, showWarnings = FALSE)
w <- function(obj, f) write_json(obj, file.path("docs/data", f), auto_unbox = TRUE, digits = 4)

resum <- list(
  reserves       = nrow(x),
  cancel         = sum(x$is_canceled),
  taxa           = mean(x$is_canceled),
  taxa_sense_nr  = mean(x$is_canceled[x$deposit_type != "Non Refund"]),
  nr_cancel      = sum(x$is_canceled == 1 & x$deposit_type == "Non Refund"),
  hotels         = x %>% group_by(hotel) %>% summarise(n = n(), taxa = mean(is_canceled)),
  desde          = as.character(min(x$arribada)),
  fins           = as.character(max(x$arribada))
)
w(resum, "resum.json")
w(dip, "diposit.json")

perfil_long <- x %>% filter(deposit_type != "Refundable") %>%
  group_by(deposit_type) %>%
  summarise(
    `Residents a Portugal`              = mean(portugal),
    `Venudes per grups o agències offline` = mean(market_segment %in% c("Groups", "Offline TA/TO")),
    `Al City Hotel (Lisboa)`            = mean(hotel == "City Hotel"),
    `Amb alguna petició especial`       = mean(total_of_special_requests > 0),
    `Cancel·lades en bloc (≥ 10 iguals)` = sum(en_bloc) / sum(is_canceled)
  ) %>%
  pivot_longer(-deposit_type, names_to = "indicador", values_to = "valor")
w(perfil_long, "perfil.json")

blocs <- x %>% filter(en_bloc) %>%
  count(hotel, agent, arribada, data_estat, deposit_type, name = "reserves") %>%
  mutate(antelacio_cancel = as.numeric(arribada - data_estat)) %>%
  arrange(data_estat)
w(blocs, "blocs.json")

w(antel, "antelacio.json")
