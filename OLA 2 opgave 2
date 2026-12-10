# =============================================================================
# OLA 2 – OPGAVE 2 SAMLET (al koden til opgave 2, med de nyeste data)
# Kør hele filen fra toppen: Cmd + A og derefter Cmd + Enter.
# Indhold: 2.1, 2.2, 2.3 og 2.4
# =============================================================================

#Opgave 2.1 – Opdatering af DI’s forbrugertillidsindikator------------
#Samme opbygning som vores gamle kode. Alt der er ændret, er markeret med # RETTET

#Første gang (fjern # og kør én gang):
#install.packages(c("remotes", "dplyr", "tidyr", "ggplot2"))
#remotes::install_github("rOpenGov/dkstat")

library(dkstat)   # RETTET: henter direkte fra DST i stedet for readxl
library(dplyr)
library(tidyr)
library(ggplot2)

#Loader data ind-----
# RETTET: i stedet for read_xlsx("ftillid_di.xlsx") osv. henter vi de nyeste tal
# direkte fra Danmarks Statistiks API med dkstat (samme metode som i opgave 1)

#Forbrugertillid (FORV1) – alle spørgsmål, alle måneder
forv1_meta <- dst_meta("FORV1", lang = "da")
forv1 <- dst_get_data(
  table = "FORV1",
  query = list(INDIKATOR = "*", Tid = "*"),
  meta_data = forv1_meta,
  lang = "da",
  parse_dst_tid = FALSE
)

#Privatforbrug (NKN1) – 2020-priser, kædede værdier, sæsonkorrigeret
nkn1_meta <- dst_meta("NKN1", lang = "da")
tekst_fra_id <- function(meta, variabel, id) {
  v <- meta$values[[variabel]]
  v$text[match(id, v$id)]
}
saeson_tekster <- nkn1_meta$values[["SÆSON"]]$text
saeson <- saeson_tekster[!grepl("ikke", saeson_tekster, ignore.case = TRUE)][1]   # RETTET: sæsonkorrigeret

forbrug <- dst_get_data(
  table = "NKN1",
  query = list(
    TRANSAKT  = tekst_fra_id(nkn1_meta, "TRANSAKT", "P31S14D"),
    PRISENHED = tekst_fra_id(nkn1_meta, "PRISENHED", "LKV_M"),
    "SÆSON"   = saeson,
    Tid = "*"
  ),
  meta_data = nkn1_meta,
  lang = "da",
  parse_dst_tid = FALSE
)

#di----------
#DI-FTI = gennemsnittet af de fire spørgsmål
di_tekster <- c(
  "Familiens økonomiske situation i dag, sammenlignet med for et år siden",
  "Danmarks økonomiske situation i dag, sammenlignet med for et år siden",
  "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",
  "Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
)

di_spm <- forv1 %>%   # RETTET: de fire spørgsmål hentes fra FORV1
  filter(grepl(paste(di_tekster, collapse = "|"), INDIKATOR))

di_maaned <- di_spm %>%   # RETTET: gennemsnit af de fire spørgsmål pr. måned
  group_by(maaned = TID) %>%
  summarise(
    DI_FTI = mean(value),
    antal = n(),
    .groups = "drop"
  ) %>%
  filter(antal == 4)   # kun måneder hvor alle fire spørgsmål er besvaret

di_kvartal <- di_maaned %>%
  mutate(
    aar = as.numeric(substr(maaned, 1, 4)),
    maaned_nr = as.numeric(substr(maaned, 6, 7)),
    kvartal_nr = ceiling(maaned_nr / 3),
    kvartal = paste0(aar, "K", kvartal_nr)
  ) %>%
  group_by(kvartal) %>%
  summarise(
    DI_FTI = mean(DI_FTI, na.rm = FALSE),
    .groups = "drop"
  )

#dst----------
dst_maaned <- forv1 %>%   # RETTET: DST's færdige indikator hentes fra FORV1
  filter(grepl("Forbrugertillidsindikatoren", INDIKATOR, fixed = TRUE)) %>%
  transmute(
    maaned = TID,
    DST_FTI = value
  )

dst_kvartal <- dst_maaned %>%
  mutate(
    aar = as.numeric(substr(maaned, 1, 4)),
    maaned_nr = as.numeric(substr(maaned, 6, 7)),
    kvartal_nr = ceiling(maaned_nr / 3),
    kvartal = paste0(aar, "K", kvartal_nr)
  ) %>%
  group_by(kvartal) %>%
  summarise(
    DST_FTI = mean(DST_FTI, na.rm = FALSE),
    .groups = "drop"
  )

#pforbrug------
forbrug_kvartal <- forbrug %>%   # RETTET: data kommer fra NKN1 i stedet for pforbrug.xlsx
  transmute(
    kvartal = TID,
    forbrug = value
  ) %>%
  mutate(
    aar = as.numeric(substr(kvartal, 1, 4)),
    kvartal_nr = as.numeric(substr(kvartal, 6, 6))
  ) %>%
  filter(aar >= 1999) %>%
  arrange(aar, kvartal_nr)

forbrug_kvartal <- forbrug_kvartal %>%
  mutate(
    realvaekst = (forbrug / lag(forbrug, 4) - 1) * 100
  )

analyse_2 <- forbrug_kvartal %>%
  select(kvartal, realvaekst) %>%
  left_join(di_kvartal, by = "kvartal") %>%
  left_join(dst_kvartal, by = "kvartal")

analyse_2 <- analyse_2 %>%
  filter(!is.na(realvaekst)) %>%
  mutate(
    realvaekst = round(realvaekst, 1),
    DI_FTI = round(DI_FTI, 1), #GØR DET PÆNT
    DST_FTI = round(DST_FTI, 1)
  )

#IGANG MED OPG 2.1 FOR REAL---------
#TJekker for NA
analyse_22_train <- analyse_2 %>%   # RETTET: hed analyse_21_ny, nu samme navn som i 2.2 og opgave 3
  filter(
    !is.na(realvaekst),
    !is.na(DI_FTI),
    !is.na(DST_FTI)
  )

#Tjek af datasættet: periode og antal kvartaler   # RETTET: nyt tjek
min(analyse_22_train$kvartal)   # 2000K1
max(analyse_22_train$kvartal)   # 2026K3
nrow(analyse_22_train)          # 107

#2 simple lineære regressioner
model_DI_22 <- lm(   # RETTET: hed model_DI_21
  realvaekst ~ DI_FTI,
  data = analyse_22_train
)

model_DST_22 <- lm(   # RETTET: hed model_DST_21
  realvaekst ~ DST_FTI,
  data = analyse_22_train
)
summary(model_DI_22)
summary(model_DST_22)

kor_DI <- cor(
  analyse_22_train$DI_FTI,
  analyse_22_train$realvaekst
)

kor_DST <- cor(
  analyse_22_train$DST_FTI,
  analyse_22_train$realvaekst
)
#Hiver R2 ud
R2_DI <- summary(model_DI_22)$r.squared
R2_DST <- summary(model_DST_22)$r.squared

#samler det i tabel så vi kan sammenligne (tabel 2b)
sammenligning_21 <- data.frame(
  indikator = c("DI-FTI", "DST-FTI"),
  korrelation = round(c(kor_DI, kor_DST), 2),
  R2_procent = round(c(R2_DI, R2_DST) * 100, 1)   # RETTET: R2 i procent
)

sammenligning_21
# RETTET: p-værdierne er taget ud af tabellen (feedback: ikke for mange p- og t-værdier)

#Nulhypotese fra summary(): H0: hældningen = 0, altså ingen sammenhæng   # RETTET: nyt
#Er p-værdien under 0,05, forkaster vi H0
summary(model_DI_22)$coefficients["DI_FTI", "Pr(>|t|)"]
summary(model_DST_22)$coefficients["DST_FTI", "Pr(>|t|)"]

#Hypotesetest for to middelværdier   # RETTET: nyt
#H0: DI og DST rammer i gennemsnit lige langt fra den faktiske vækst
fejl_DI <- abs(residuals(model_DI_22))
fejl_DST <- abs(residuals(model_DST_22))

mean(fejl_DI)    # gennemsnitlig fejl for DI i procentpoint
mean(fejl_DST)   # gennemsnitlig fejl for DST i procentpoint

t.test(fejl_DI, fejl_DST, paired = TRUE)

#Baum-perioden: 2000K1 til 2016K2
baum_data <- analyse_2 %>%
  filter(
    kvartal >= "2000K1",
    kvartal <= "2016K2"
  )

baum_lm <- lm(
  realvaekst ~ DI_FTI,
  data = baum_data
)

summary(baum_lm)
#0.444 R2 Baum 0.54   # RETTET: nye tal med sæsonkorrigerede data (før 0.45)
#0.67 korrelation Baum 0.73   # RETTET: nye tal med sæsonkorrigerede data (før 0.671)
cor(
  baum_data$DI_FTI,
  baum_data$realvaekst,
  use = "complete.obs"
)

#Videre refleksion: hvert spørgsmål for sig (tabel 2c)   # RETTET: nyt
spg_kvartal <- forv1 %>%
  filter(!is.na(value)) %>%
  mutate(
    aar = as.numeric(substr(TID, 1, 4)),
    maaned_nr = as.numeric(substr(TID, 6, 7)),
    kvartal = paste0(aar, "K", ceiling(maaned_nr / 3))
  ) %>%
  group_by(INDIKATOR, kvartal) %>%
  summarise(vaerdi = mean(value), .groups = "drop") %>%
  inner_join(analyse_22_train %>% select(kvartal, realvaekst), by = "kvartal")

tabel_2c <- spg_kvartal %>%
  group_by(INDIKATOR) %>%
  summarise(korrelation = round(cor(vaerdi, realvaekst), 2), .groups = "drop") %>%
  arrange(desc(korrelation))

print(as.data.frame(tabel_2c))


#PLOTTER DEM SÅ VI KAN SE FORSKELLEN (figur 5)

plotdata <- analyse_22_train   # RETTET: de nyeste data (2000K1–2026K3)

x_labels <- plotdata$kvartal
di <- plotdata$DI_FTI
dst <- plotdata$DST_FTI
realv <- plotdata$realvaekst

net_min <- -40
net_max <- 30
pct_max <- 15

scale_factor <- net_max / pct_max   # 30 / 15 = 2: 1 % vækst = 2 nettotal
realv_scaled <- realv * scale_factor

year_pos_index <- grep("K1$", x_labels)
year_labels <- substring(x_labels[year_pos_index], 3, 4)

par(mar = c(5, 4.5, 4, 4.5), bg = "white")

bar_mid <- barplot(
  realv_scaled,
  col = "grey75",   # RETTET: søjler grå, så blå kun er DI
  border = NA,
  space = 0.15,
  axes = FALSE,
  ylim = c(net_min, net_max),
  xlab = "",
  ylab = "",
  main = "DI's og DST's forbrugertillidsindikator følger privatforbruget"
)

abline(h = seq(net_min, net_max, by = 10), col = "grey85", lwd = 0.8)
abline(h = 0, col = "grey55", lwd = 1)

lines(bar_mid, di, col = "#1F5FA8", lwd = 2.5)   # RETTET: DI blå
lines(bar_mid, dst, col = "#C62828", lwd = 2)    # RETTET: DST rød

venstre <- c(-40, -20, -10, 0, 10, 20, 30)
axis(side = 2, at = venstre, labels = venstre, las = 1)
mtext("Nettotal", side = 2, line = 2.8, cex = 1.1)

axis(
  side = 4,
  at = venstre,
  labels = paste0(venstre / scale_factor, "%"),   # RETTET: rigtige procenttal
  las = 1
)
mtext("Pct.", side = 4, line = 2.8, cex = 1.1)

axis(side = 1, at = bar_mid[year_pos_index], labels = year_labels)

legend(
  "topleft",
  legend = c(
    "DI's forbrugertillidsindikator",
    "DST's forbrugertillidsindikator",
    "Årlig realvækst i privatforbruget (højre akse)"
  ),
  col = c("#1F5FA8", "#C62828", "grey75"),   # RETTET: samme farver som linjerne
  lwd = c(3.5, 3.5, NA),
  pch = c(NA, NA, 15),
  pt.cex = 1.6,
  bty = "n",
  cex = 0.95
)

box()

#Figur REPLICA: genskabelse af Baums figur, 2000K1–2016K2   # RETTET: lavet igen med sæsonkorrigerede data, farver og akser som Baum
plotdata_baum <- baum_data

x_labels <- plotdata_baum$kvartal
di <- plotdata_baum$DI_FTI
realv <- plotdata_baum$realvaekst

net_max <- 25
pct_max <- 8
scale_factor <- net_max / pct_max   # 25 / 8: samme akser som Baum
realv_scaled <- realv * scale_factor

year_pos_index <- grep("K1$", x_labels)
year_labels <- substring(x_labels[year_pos_index], 3, 4)

par(mar = c(7, 4.5, 4, 4.5), bg = "white")

bar_mid <- barplot(
  realv_scaled,
  col = "#2FA4DC",   # blå søjler som i Baum
  border = NA,
  space = 0.15,
  axes = FALSE,
  ylim = c(-net_max, net_max),
  xlab = "",
  ylab = "",
  main = "DI's forbrugertillidsindikator følger i højere grad privatforbruget"
)

abline(h = 0, col = "grey55", lwd = 1)

lines(bar_mid, di, col = "grey35", lwd = 2.5)   # grå linje som i Baum

venstre <- c(-25, -17, -8, 0, 8, 17, 25)
hoejre <- c(-8, -5, -3, 0, 3, 5, 8)
axis(side = 2, at = venstre, labels = venstre, las = 1)
mtext("Nettotal", side = 2, line = 2.8, cex = 1)
axis(side = 4, at = hoejre * scale_factor, labels = hoejre, las = 1)
mtext("Pct.", side = 4, line = 2.8, cex = 1)

axis(side = 1, at = bar_mid[year_pos_index], labels = year_labels)

legend(
  "bottomleft",
  inset = c(0, -0.28),
  xpd = TRUE,
  legend = c(
    "DI's forbrugertillidsindikator",
    "Årlig realvækst pr. kvartal i privatforbruget (højre akse)"
  ),
  col = c("grey35", "#2FA4DC"),
  lwd = c(3, NA),
  pch = c(NA, 15),
  pt.cex = 1.8,
  bty = "n",
  cex = 0.85
)
box()

#OPG 2.2 ---------
#Forudsiger 2026K4, fordi forbruget kun er offentliggjort til og med 2026K3   # RETTET: før 2026K3
#Forbrugertillid i 2026K4: oktober og november er kendt, december mangler
di_maaned %>% filter(maaned >= "2026M10")
dst_maaned %>% filter(maaned >= "2026M10")

#ANTAGELSE: december ligger på gennemsnittet af oktober og november   # RETTET: nyt
#Så er kvartalsgennemsnittet det samme som gennemsnittet af de kendte måneder
ny_DI_2026K4 <- di_kvartal %>% filter(kvartal == "2026K4")
ny_DST_2026K4 <- dst_kvartal %>% filter(kvartal == "2026K4")
ny_DI_2026K4
ny_DST_2026K4

#Forudsigelser
pred_DI_2026K4 <- predict(
  model_DI_22, newdata = ny_DI_2026K4
)
pred_DST_2026K4 <- predict(
  model_DST_22, newdata = ny_DST_2026K4
)
pred_DI_2026K4
pred_DST_2026K4

#Niveau med 2025K4 som basis (samme kvartal året før)
basis <- forbrug_kvartal$forbrug[
  forbrug_kvartal$kvartal == "2025K4"
]
basis
forbrug_2026K4_DI <- basis *
  (1 + as.numeric(pred_DI_2026K4) / 100)
forbrug_2026K4_DST <- basis *
  (1 + as.numeric(pred_DST_2026K4) / 100)

forbrug_2026K4_DI
forbrug_2026K4_DST

#Historiske K4: gennemsnitlig realvækst i fjerde kvartal   # RETTET: nyt (feedback)
k4 <- forbrug_kvartal %>%
  filter(kvartal_nr == 4, !is.na(realvaekst)) %>%
  arrange(aar)
tail(k4 %>% select(kvartal, realvaekst), 10)
mean(tail(k4$realvaekst, 10))   # sidste 10 år
mean(tail(k4$realvaekst, 4))    # sidste 4 år

#Hvordan gik vores gamle forudsigelse af 2026K3?   # RETTET: nyt, en forudsigelse er ikke et facit
model_DI_gammel <- lm(
  realvaekst ~ DI_FTI,
  data = analyse_22_train %>% filter(kvartal <= "2026K2")
)
predict(model_DI_gammel, newdata = analyse_22_train %>% filter(kvartal == "2026K3"))
analyse_22_train %>% filter(kvartal == "2026K3")

#OPG 2.3 ---------
#Residual standard error (de gennemsnitlige regnefejl fra modellens side)
sigma(model_DI_22)
sigma(model_DST_22)

#Et interval for prediction, der med 95% sandsynlighed lander i det interval   # RETTET: 2026K4 i stedet for 2026K3
predict(model_DI_22, newdata = ny_DI_2026K4,
        interval = "prediction", level = 0.95)
predict(model_DST_22, newdata = ny_DST_2026K4,
        interval = "prediction", level = 0.95)

#Residualer og estimerede værdier samlet i én df
resid_data <- analyse_22_train %>%
  mutate(
    estimeret_DI = fitted(model_DI_22),
    residual_DI = residuals(model_DI_22),
    estimeret_DST = fitted(model_DST_22),
    residual_DST = residuals(model_DST_22)
  )

#Residualplot for DI
ggplot(resid_data, aes(x = estimeret_DI, y = residual_DI)) +
  geom_point(colour = "#1F5FA8", size = 2) +   # RETTET: DI blå
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Residualplot for DI-modellen",
    subtitle = "Residualer i forhold til modellens estimerede værdier",
    x = "Estimeret årlig realvækst (%)",
    y = "Residual (procentpoint)"
  ) +
  theme_minimal()

#Histogrammer over residualerne
ggplot(resid_data, aes(x = residual_DI)) +
  geom_histogram(binwidth = 0.5, fill = "#1F5FA8", colour = "white") +   # RETTET: DI blå
  labs(title = "Residualer for DI", x = "Residualer", y = "Antal") +
  theme_minimal()

ggplot(resid_data, aes(x = residual_DST)) +
  geom_histogram(binwidth = 0.5, fill = "#C62828", colour = "white") +   # RETTET: DST rød (før grøn)
  labs(title = "Residualer for DST", x = "Residualer", y = "Antal") +
  theme_minimal()

#Andel af kvartaler, hvor modellen rammer inden for 1 procentpoint (før 38,1 %)
mean(abs(resid_data$residual_DI) < 1) * 100
mean(abs(resid_data$residual_DST) < 1) * 100

#Største og mindste residualer (outliers i histogrammet)
range(resid_data$residual_DI)
range(resid_data$residual_DST)

#Perioder med store fejl   # RETTET: nyt (feedback)
resid_data %>%
  select(kvartal, realvaekst, estimeret_DI, residual_DI) %>%
  arrange(desc(abs(residual_DI))) %>%
  head(8)
resid_data %>%
  select(kvartal, realvaekst, estimeret_DST, residual_DST) %>%
  arrange(desc(abs(residual_DST))) %>%
  head(8)

#OPG 2.4 ---------
#Fremskriver forbrugertilliden med en trendlinje
di_forecast_data <- di_maaned %>%
  filter(maaned >= "2000M01") %>%   # fra januar 2000 ligesom før
  arrange(maaned) %>%
  mutate(tid = seq_len(n()))   # laver kolonne tid og tæller 1,2,3,4 osv
nrow(di_forecast_data)         # antal måneder fra januar 2000 til november 2026   # RETTET: før 321
model_DI_FTI <- lm(DI_FTI ~ tid,
                   data = di_forecast_data)

dst_forecast_data <- dst_maaned %>%
  filter(maaned >= "2000M01") %>%
  arrange(maaned) %>%
  mutate(tid = seq_len(n()))
nrow(dst_forecast_data)
model_DST_FTI <- lm(DST_FTI ~ tid,
                    data = dst_forecast_data)

coef(model_DI_FTI)    # hældning = fald pr. måned
coef(model_DST_FTI)

#Fremtidige måneder: december 2026 til december 2028   # RETTET: før oktober 2026 til december 2028
sidste_tid <- nrow(di_forecast_data)
fremtid_tid <- data.frame(tid = (sidste_tid + 1):(sidste_tid + 25))
fremtid_tid$maaned <- c("2026M12",
                        paste0(rep(2027:2028, each = 12), "M", sprintf("%02d", 1:12)))
fremtid_tid$DI_FTI <- predict(
  model_DI_FTI, newdata = fremtid_tid
)
fremtid_tid$DST_FTI <- predict(
  model_DST_FTI, newdata = fremtid_tid
)
range(fremtid_tid$tid)

#Kvartalsgennemsnit af de fremskrevne måneder
#2026K4 kommer fra 2.2 (oktober og november er målt), så trenden bruges fra 2027K1   # RETTET
fti_fremtid_kvartal <- fremtid_tid %>%
  mutate(kvartal = paste0(substr(maaned, 1, 4), "K",
                          ceiling(as.numeric(substr(maaned, 6, 7)) / 3))) %>%
  filter(kvartal >= "2027K1") %>%
  group_by(kvartal) %>%
  summarise(DI_FTI = mean(DI_FTI), DST_FTI = mean(DST_FTI), .groups = "drop")

#De fremskrevne FTI-tal sættes ind i forbrugsmodellerne fra 2.2
fti_fremtid_kvartal$vaekst_DI <- predict(
  model_DI_22, newdata = fti_fremtid_kvartal
)
fti_fremtid_kvartal$vaekst_DST <- predict(
  model_DST_22, newdata = fti_fremtid_kvartal
)

#Alle fremtidige kvartaler: 2026K4 fra 2.2 og 2027K1-2028K4 fra trenden
alle_vaekst <- bind_rows(
  data.frame(kvartal = "2026K4",
             DI_FTI = ny_DI_2026K4$DI_FTI, DST_FTI = ny_DST_2026K4$DST_FTI,
             vaekst_DI = as.numeric(pred_DI_2026K4),
             vaekst_DST = as.numeric(pred_DST_2026K4)),
  fti_fremtid_kvartal
)
alle_vaekst

#Løkke: forbrugsniveau for hvert fremtidigt kvartal
forbrug_DI <- forbrug_kvartal %>% select(kvartal, forbrug)
forbrug_DST <- forbrug_kvartal %>% select(kvartal, forbrug)

for (k in alle_vaekst$kvartal) {
  sidste_aar <- paste0(as.numeric(substr(k, 1, 4)) - 1, "K", substr(k, 6, 6))

  basis <- forbrug_DI$forbrug[forbrug_DI$kvartal == sidste_aar]
  vaekst <- alle_vaekst$vaekst_DI[alle_vaekst$kvartal == k]
  nyt_forbrug <- basis * (1 + vaekst / 100)
  forbrug_DI <- bind_rows(forbrug_DI, data.frame(kvartal = k, forbrug = nyt_forbrug))

  basis <- forbrug_DST$forbrug[forbrug_DST$kvartal == sidste_aar]
  vaekst <- alle_vaekst$vaekst_DST[alle_vaekst$kvartal == k]
  nyt_forbrug <- basis * (1 + vaekst / 100)
  forbrug_DST <- bind_rows(forbrug_DST, data.frame(kvartal = k, forbrug = nyt_forbrug))
}

#Helårsvækst: summerer de fire kvartaler og beregner væksten fra året før
aar_DI <- forbrug_DI %>%
  mutate(aar = as.integer(substr(kvartal, 1, 4))) %>%
  group_by(aar) %>%
  summarise(aarsforbrug = sum(forbrug), .groups = "drop") %>%
  arrange(aar) %>%
  mutate(aarsvaekst =
           (aarsforbrug / lag(aarsforbrug) - 1) * 100)

aar_DST <- forbrug_DST %>%
  mutate(aar = as.integer(substr(kvartal, 1, 4))) %>%
  group_by(aar) %>%
  summarise(aarsforbrug = sum(forbrug), .groups = "drop") %>%
  arrange(aar) %>%
  mutate(aarsvaekst =
           (aarsforbrug / lag(aarsforbrug) - 1) * 100)

aar_DI %>% filter(aar >= 2025)
aar_DST %>% filter(aar >= 2025)

#Figur 6: egne fremskrivninger sammenlignet med DI og Nationalbanken
figur_6_data <- data.frame(
  aar = rep(c("2026", "2027", "2028"), times = 4),
  kilde = rep(c("DI maj 2026", "Nationalbanken september 2026",
                "Vores DI-model", "Vores DST-model"), each = 3),
  vaekst = c(1.8, 2.5, NA,
             1.8, 2.1, 2.0,
             aar_DI$aarsvaekst[match(2026:2028, aar_DI$aar)],
             aar_DST$aarsvaekst[match(2026:2028, aar_DST$aar)])
)
figur_6_data$kilde <- factor(figur_6_data$kilde,
                             levels = c("DI maj 2026", "Nationalbanken september 2026",
                                        "Vores DI-model", "Vores DST-model"))

ggplot(figur_6_data, aes(x = aar, y = vaekst, fill = kilde)) +
  geom_col(position = position_dodge(width = 0.85), width = 0.8, na.rm = TRUE) +
  geom_text(aes(label = ifelse(is.na(vaekst), "",
                               paste0(format(round(vaekst, 1), decimal.mark = ","), "%"))),
            position = position_dodge(width = 0.85),
            vjust = ifelse(figur_6_data$vaekst >= 0, -0.4, 1.3), size = 3.5) +
  geom_hline(yintercept = 0, colour = "grey40") +
  scale_fill_manual(values = c("DI maj 2026" = "#1F5FA8",                      # RETTET: DI blå
                               "Nationalbanken september 2026" = "grey55",
                               "Vores DI-model" = "#9DBBE0",                  # lyseblå = vores DI
                               "Vores DST-model" = "#C62828")) +              # RETTET: DST rød
  labs(title = "Prognoser for realvæksten i privatforbruget",
       subtitle = "Sammenligning af egne modeller, DI og Nationalbanken",
       x = "År", y = "Årlig realvækst (%)", fill = "") +
  theme_minimal() +
  theme(legend.position = "bottom")
