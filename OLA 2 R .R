# ============================================================
# Opgave 1
# ============================================================

library(dkstat)
library(dplyr)
library(readr)
library(ggplot2)

# find tabellen
dst_search("postnumre")

# hent metadata
postmeta <- dst_meta("POSTNR1")

# find nyeste år
nyeste_aar <- max(as.numeric(postmeta$values$Tid$id))

# hent DST-data
queryPost <- list(PNR20="*", KØN="I alt", ALDER="Alder i alt", Tid=as.character(nyeste_aar))
dfPost_raw <- dst_get_data(table="POSTNR1",query=queryPost,lang="da")

# hent boligdata
boligsiden_raw <- read_csv("https://raw.githubusercontent.com/MariaHaugaard/OLA-2/main/boligsiden.csv", locale=locale(decimal_mark=",",grouping_mark="."))

# undersøg DST-data
postmeta$variables
str(postmeta$values)
names(dfPost_raw)
dim(dfPost_raw)
str(dfPost_raw)
View(dfPost_raw)

# undersøg boligdata
names(boligsiden_raw)
dim(boligsiden_raw)
str(boligsiden_raw)
View(boligsiden_raw)

#---------------------------
# Opgave 1.1
#---------------------------

# behold relevante variable
dfPost <- dfPost_raw |> select(PNR20,value)

# lav postnummer
dfPost$postnr <- substr(dfPost$PNR20,1,4)

# lav bynavn
dfPost$by <- sub("^[0-9]+ ","",dfPost$PNR20)
dfPost$by <- sub(" \\(.*\\)$","",dfPost$by)
dfPost$by <- sub("^[0-9]+ ","",dfPost$by)

# omdøb value
names(dfPost)[names(dfPost)=="value"] <- "indbyggertal"

# fjern Hele landet
dfPost <- dfPost[dfPost$by!="Hele landet",]

# behold det vi skal bruge
dfPost <- dfPost |> select(postnr,by,indbyggertal)

# lav samlet bynavn
dfPost$by_samlet <- dfPost$by
dfPost$by_samlet <- sub(" [A-ZÆØÅ]{1,2}$","",dfPost$by_samlet)
dfPost$by_samlet <- sub(" (Nord|Syd|Øst|Vest)$","",dfPost$by_samlet)

# kontroller data
names(dfPost)
dim(dfPost)
View(dfPost)

# samle indbyggertal pr. by
bydata <- dfPost |> group_by(by_samlet) |> summarise(indbyggertal_by=sum(indbyggertal)) |> arrange(desc(indbyggertal_by))

# undersøg bydata
names(bydata)
dim(bydata)
View(bydata)

# top 10 byer
top10byer <- bydata |> slice(1:10) |> rename(by=by_samlet,indbyggertal=indbyggertal_by)

top10byer

#---------------------------
# Opgave 1.2
#---------------------------

# lav bykategori

bydata$bycat <- cut(
  bydata$indbyggertal_by,
  breaks = c(0, 200, 10000, 100000, Inf),
  labels = c("Landdistrikter", "Mindre byer", "Mellemstore byer", "Storbyer"),
  right = FALSE
)

# undersøg kategorierne
table(bydata$bycat)
View(bydata)

# sæt samlet indbyggertal og bykategori tilbage på postnumrene
dfPost <- dfPost |> left_join(bydata,by="by_samlet")

# kontroller færdigt datasæt
names(dfPost)
dim(dfPost)
sum(is.na(dfPost$bycat))
View(dfPost)

# Tæl byer i hver kategori
antal_byer <- table(bydata$bycat)

#---------------------------
# GRAF TIL Opgave 1.2
#---------------------------

# Vend rækkefølgen, så Landdistrikter står øverst
antal_byer <- rev(antal_byer)

gamle_marginer <- par(mar = c(5.5, 9.5, 3, 1))

placeringer <- barplot(
  antal_byer,
  horiz = TRUE,
  las = 1,
  col = "steelblue",
  border = NA,
  main = "Antal byer i hver kategori",
  xlab = "Antal byer",
  xlim = c(0, max(antal_byer) * 1.2 + 1)
)

# Skriv antallet ved hver søjle
text(
  x = as.numeric(antal_byer),
  y = placeringer,
  labels = as.numeric(antal_byer),
  pos = 4
)

mtext(
  "Kilde: Danmarks Statistik og egne beregninger.",
  side = 1, line = 4.5, adj = 0, cex = 0.8
)

par(gamle_marginer)

#---------------------------
# Opgave 1.3
#---------------------------

# lav kopi af boligdata
boligsiden <- boligsiden_raw |> select(postnr,by,pris,kvmpris)

# samme datatype på postnummer
boligsiden$postnr <- as.character(boligsiden$postnr)

dfPost$postnr <- as.character(dfPost$postnr)

# undersøg postnumrene
sum(is.na(boligsiden$postnr))
sum(duplicated(dfPost$postnr))

# find postnumre som ikke matcher
boligsiden |> filter(!is.na(postnr)) |> anti_join(dfPost,by="postnr") |> distinct(postnr,by)

# ret de tre fejlregistreringer
boligsiden$postnr[boligsiden$postnr=="0" & boligsiden$by=="9632"] <- "9632"
boligsiden$postnr[boligsiden$postnr=="0" & boligsiden$by=="6933"] <- "6933"
boligsiden$postnr[boligsiden$postnr=="1" & boligsiden$by=="3400"] <- "3400"

# merge på postnummer
boligsiden_merge <- boligsiden |> left_join(dfPost |> select(postnr,bycat),by="postnr")

# behold samme output som før
boligsiden_merge <- boligsiden_merge |> select(by,pris,kvmpris,bycat)

# kontroller før NA fjernes
dim(boligsiden_merge)
sum(is.na(boligsiden_merge$bycat))
sum(is.na(boligsiden_merge$kvmpris))

# fjern observationer som ikke kan bruges i analysen
boligsiden_merge <- boligsiden_merge |> filter(!is.na(bycat),!is.na(kvmpris))

# kontroller færdigt datasæt
names(boligsiden_merge)
dim(boligsiden_merge)
sum(is.na(boligsiden_merge$bycat))
sum(is.na(boligsiden_merge$kvmpris))
View(boligsiden_merge)

#---------------------------
# Opgave 1.4
#---------------------------

# gennemsnitlig kvmpris pr. bykategori
kvmpris_bycat <- boligsiden_merge |> group_by(bycat) |> summarise(kvmpris=mean(kvmpris))

kvmpris_bycat

#---------------------------
# GRAF TIL Opgave 1.4
#---------------------------

# Gennemsnitlig kvadratmeterpris og antal boliger pr. bykategori
kvmpris_bycat <- boligsiden_merge |>
  filter(!is.na(bycat), !is.na(kvmpris)) |>
  group_by(bycat) |>
  summarise(
    kvmpris = mean(kvmpris),
    antal = n(),
    .groups = "drop"
  )

kvmpris_bycat

# Formatér priser og antal med dansk tusindtalsseparator
format_tal <- function(x) {
  formatC(x, format = "f", digits = 0, big.mark = ".")
}

ggplot(kvmpris_bycat, aes(x = bycat, y = kvmpris)) +
  geom_col(fill = "steelblue", width = 0.7) +
  geom_text(
    aes(label = paste0(format_tal(kvmpris), " kr.\n(n = ", format_tal(antal), ")")),
    vjust = -0.3,
    size = 3.8
  ) +
  scale_y_continuous(
    labels = format_tal,
    expand = expansion(mult = c(0, 0.18))
  ) +
  labs(
    title = "Kvadratmeterprisen er højest i storbyerne",
    x = "Bykategori",
    y = "Gennemsnitlig kvadratmeterpris (kr./m²)",
    caption = "Kilde: Boligsiden, Danmarks Statistik og egne beregninger."
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank()
  )

# Hvilke bynavne er klassificeret som landdistrikter i opgave 1.2?
bydata |>
  filter(bycat == "Landdistrikter") |>
  select(by_samlet, indbyggertal_by)

# Hvilken bolig indgår i søjlen i opgave 1.4?
boligsiden_merge |>
  filter(bycat == "Landdistrikter", !is.na(kvmpris)) |>
  select(by, kvmpris)

#---------------------------
# GRAF 2 TIL Opgave 1.4
#---------------------------

prisgraf <- kvmpris_bycat |>
  filter(bycat != "Landdistrikter")

referencepris <- prisgraf |>
  filter(bycat == "Mindre byer") |>
  pull(kvmpris)

format_pris <- function(x) {
  formatC(x, format = "f", digits = 0, big.mark = ".")
}

prisgraf <- prisgraf |>
  mutate(
    forskel_pct = (kvmpris / referencepris - 1) * 100,
    bycat = factor(bycat, levels = c("Storbyer", "Mellemstore byer", "Mindre byer")),
    etiket = paste0(
      format_pris(kvmpris), " kr./m²\n",
      if_else(bycat == "Mindre byer", "Reference", sprintf("%+.0f %%", forskel_pct))
    )
  )

ggplot(prisgraf, aes(x = kvmpris, y = bycat)) +
  geom_col(fill = "steelblue", width = 0.6) +
  geom_vline(
    xintercept = referencepris,
    linetype = "dashed",
    colour = "grey30"
  ) +
  geom_text(aes(label = etiket), hjust = -0.12, size = 4) +
  scale_x_continuous(
    labels = format_pris,
    expand = expansion(mult = c(0, 0.30))
  ) +
  labs(
    title = "En kvadratmeter koster cirka dobbelt så meget i storbyerne",
    subtitle = "Procenterne viser prisforskellen i forhold til mindre byer",
    x = "Gennemsnitlig kvadratmeterpris (kr./m²)",
    y = NULL,
    caption = paste(
      "Landdistrikter er udeladt, fordi kategorien kun indeholder én bolig.",
      "Kilde: Boligsiden, Danmarks Statistik og egne beregninger.",
      sep = "\n"
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.caption.position = "plot",
    plot.caption = element_text(hjust = 0)
  )

# ============================================================
#Besvarelse af 2.1
# ============================================================

library(dkstat)

#Privatforbrug fra NKH1
forbrugMeta <- dst_meta("NKH1")

forbrugMeta$variables
str(forbrugMeta$values)

queryForbrug <- list(
  "P.31 Husholdningernes forbrugsudgifter",
  "2020-priser, kædede værdier",
  "Sæsonkorrigeret",
  "*"
)

names(queryForbrug) <- forbrugMeta$variables$id

forbrugRaw <- dst_get_data(
  "NKH1",
  query = queryForbrug,
  parse_dst_tid = FALSE
)

#Behold perioden 1999K1-2026K3
forbrugRaw <- forbrugRaw[
  forbrugRaw$TID >= "1999K1" &
    forbrugRaw$TID <= "2026K3",
]

#Sorter kvartalerne
forbrugRaw <- forbrugRaw[order(forbrugRaw$TID), ]

#Lav det samme format som Excel-filen havde
forbrug <- data.frame(
  t(forbrugRaw$value),
  check.names = FALSE
)

colnames(forbrug) <- forbrugRaw$TID


#Forbrugerforventninger fra FORV1
FTIMeta <- dst_meta("FORV1")

FTIMeta$variables
str(FTIMeta$values)

DI_spoergsmaal <- c(
  "Familiens økonomiske situation i dag, sammenlignet med for et år siden",
  "Danmarks økonomiske situation i dag, sammenlignet med for et år siden",
  "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",
  "Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
)

queryFTI <- list(
  INDIKATOR = DI_spoergsmaal,
  Tid = "*"
)

FTIRaw <- dst_get_data(
  "FORV1",
  query = queryFTI,
  parse_dst_tid = FALSE
)

#Behold perioden 2000M01-2026M11
FTIRaw <- FTIRaw[
  FTIRaw$TID >= "2000M01" &
    FTIRaw$TID <= "2026M11",
]

#Lav data i samme brede format som Excel-filen
FTI <- reshape(
  FTIRaw[, c("INDIKATOR", "TID", "value")],
  idvar = "INDIKATOR",
  timevar = "TID",
  direction = "wide"
)

colnames(FTI) <- sub("value.", "", colnames(FTI), fixed = TRUE)
colnames(FTI)[1] <- "Variabel"

forbrugerforventninger_2026 <- FTI

#Danmarks Statistiks officielle FTI
queryDST <- list(
  INDIKATOR = "Forbrugertillidsindikatoren",
  Tid = "*"
)

DSTRaw <- dst_get_data(
  "FORV1",
  query = queryDST,
  parse_dst_tid = FALSE
)

DSTRaw <- DSTRaw[
  DSTRaw$TID >= "2000M01" &
    DSTRaw$TID <= "2026M11",
]

DST <- data.frame(
  Variabel = "Forbrugertillidsindikatoren",
  t(DSTRaw$value),
  check.names = FALSE
)

colnames(DST)[-1] <- DSTRaw$TID


# 1. Hent datoerne
datoer <- colnames(FTI)[-1]

# 2. Lav datasæt til kvartaler
FTIKvartal <- FTI

# 3. Giv første kolonne navnet Variabel
colnames(FTIKvartal)[1] <- "Variabel"

# 4. Lav månedskolonnerne om til numeric
FTIKvartal[, -1] <- lapply(FTIKvartal[, -1], as.numeric)

# 5. Find år
aar <- substr(datoer, 1, 4)

# 6. Find måned
maaned <- as.numeric(substr(datoer, 6, 7))

# 7. Lav kvartalsnummer
kvartal <- (maaned - 1) %/% 3 + 1

# 8. Lav kvartalsnavne
kvartalNavn <- paste0(aar, "Q", kvartal)

# 9. Beregn gennemsnittet for hvert kvartal
kvartalsData <- sapply(
  unique(kvartalNavn),
  function(x) {
    rowMeans(
      FTIKvartal[, -1][, kvartalNavn == x, drop = FALSE],
      na.rm = TRUE
    )
  }
)

# 10. Sæt variabelnavnene på igen
FTIKvartalsData <- data.frame(
  Variabel = FTIKvartal$Variabel,
  kvartalsData,
  check.names = FALSE
)

View(FTIKvartalsData)

#Lav selve DI's forbrugertillidsindikator
DI_FTI <- colMeans(
  FTIKvartalsData[, -1],
  na.rm = TRUE
)

DI_FTI_data <- data.frame(
  kvartal = colnames(FTIKvartalsData)[-1],
  DI_FTI = DI_FTI
)

View(DI_FTI_data)

#Forbrug
datoerForbrug <- colnames(forbrug)

#fordi FTI bruger Q, ændrer vi K til Q:
datoerForbrug <- gsub("K", "Q", datoerForbrug)

forbrugVærdi <- as.numeric(forbrug[1, ])

forbrugData <- data.frame(
  kvartal = datoerForbrug,
  forbrug = forbrugVærdi
)

View(forbrugData)

#Sammenligning
#Vi skal IKKE regressere på selve forbrugsniveauet
forbrugData$realvækst <- NA

forbrugData$realvækst[5:nrow(forbrugData)] <-
  (
    forbrugData$forbrug[5:nrow(forbrugData)] /
      forbrugData$forbrug[1:(nrow(forbrugData) - 4)]
    - 1
  ) * 100

#Fælles karakterer
fellesKvartaler <- intersect(
  DI_FTI_data$kvartal,
  forbrugData$kvartal
)

#regressionsdatasættet
regData_DI <- data.frame(
  kvartal = fellesKvartaler,
  DI_FTI = DI_FTI_data$DI_FTI[
    match(fellesKvartaler, DI_FTI_data$kvartal)
  ],
  realvækst = forbrugData$realvækst[
    match(fellesKvartaler, forbrugData$kvartal)
  ]
)

View(regData_DI)

#Linear regression for DI
linearregressionDI <- lm(
  realvækst ~ DI_FTI,
  data = regData_DI
)

summary(linearregressionDI)

#---------------------------
# GRAF TIL Opgave 2.1
#---------------------------

# Datasæt til figuren
grafData <- regData_DI

# Find placeringer til årstal på x-aksen
aarPos <- seq(1, nrow(grafData), by = 4)
aarLabels <- substr(grafData$kvartal[aarPos], 3, 4)

# Gør plads til akser og forklaring
par(mar = c(7, 5, 4, 5), xpd = FALSE)

# 1. Lav søjler for realvækst
barMid <- barplot(
  grafData$realvækst,
  col = "deepskyblue3",
  border = NA,
  ylim = c(-10, 10),
  axes = FALSE,
  space = 0.15,
  main = "DI's forbrugertillidsindikator følger i højere grad privatforbruget"
)

# X-akse
axis(1, at = barMid[aarPos], labels = aarLabels, tick = FALSE)

# Højre y-akse til realvækst
axis(4, at = c(-10, -5, 0, 5, 10), las = 1)
mtext("Pct.", side = 4, line = 2)

# 2. Læg DI-FTI ovenpå
par(new = TRUE)

plot(
  x = barMid,
  y = grafData$DI_FTI,
  type = "n",
  axes = FALSE,
  xlab = "",
  ylab = "",
  ylim = c(-45, 45),
  xlim = range(barMid)
)

# Venstre y-akse til DI-FTI
axis(2, at = c(-45, -30, -15, 0, 15, 30, 45), las = 1)
mtext("Nettotal", side = 2, line = 2)

# Hjælpelinjer
abline(h = c(-45, -30, -15, 0, 15, 30, 45),
       col = "grey85", lty = 1)

# DI-linjen
lines(barMid, grafData$DI_FTI, lwd = 2.5, col = "grey30")

box()

#Forklaring på hvilke linje viser hvad
legend(
  "bottom",
  inset = -0.28,
  legend = c("DI's forbrugertillidsindikator",
             "Årlig realvækst pr. kvartal i privatforbruget (højre akse)"),
  col = c("grey30", "deepskyblue3"),
  lty = c(1, NA),
  lwd = c(2.5, NA),
  pch = c(NA, 15),
  pt.cex = c(NA, 1.8),
  bty = "n",
  xpd = TRUE
)

# Korrelation mellem DI-FTI og realvækst
kor_DI <- cor(
  regData_DI$realvækst,
  regData_DI$DI_FTI,
  use = "complete.obs"
)

kor_DI

#Sammenligning med forbrugertillidsindikatoren fra DANMARKS STATESTIK

# 1. Hent datoerne
datoerDST <- colnames(DST)[-1]

# 2. Lav datasæt til kvartaler
DSTKvartal <- DST

# 3. Giv første kolonne navnet Variabel
colnames(DSTKvartal)[1] <- "Variabel"

# 4. Lav månedskolonnerne om til numeric
DSTKvartal[, -1] <- lapply(DSTKvartal[, -1], as.numeric)

# 5. Find år
aarDST <- substr(datoerDST, 1, 4)

# 6. Find måned
maanedDST <- as.numeric(substr(datoerDST, 6, 7))

# 7. Lav kvartalsnummer
kvartalDST <- (maanedDST - 1) %/% 3 + 1

# 8. Lav kvartalsnavne
kvartalNavnDST <- paste0(aarDST, "Q", kvartalDST)

# Beregn gennemsnittet for hvert kvartal
DSTkvartalsData <- sapply(
  unique(kvartalNavnDST),
  function(x) {
    rowMeans(
      DSTKvartal[, -1][, kvartalNavnDST == x, drop = FALSE],
      na.rm = TRUE
    )
  }
)

#Lav datasæt med kvartal og DST-FTI
DSTKvartalsData <- data.frame(
  kvartal = unique(kvartalNavnDST),
  DST_FTI = as.numeric(DSTkvartalsData)
)

View(DSTKvartalsData)

#Fælles kvartaler med privatforbrug
fællesKvartalerDST <- intersect(
  DSTKvartalsData$kvartal,
  forbrugData$kvartal
)

#Lav regressionsdatasættet
regData_DST <- data.frame(
  kvartal = fællesKvartalerDST,
  
  DST_FTI = DSTKvartalsData$DST_FTI[
    match(
      fællesKvartalerDST,
      DSTKvartalsData$kvartal
    )
  ],
  
  realvækst = forbrugData$realvækst[
    match(
      fællesKvartalerDST,
      forbrugData$kvartal
    )
  ]
)

View(regData_DST)

# Korrelation
kor_DST <- cor(
  regData_DST$realvækst,
  regData_DST$DST_FTI,
  use = "complete.obs"
)

kor_DST

#Linear Regression for DST
model_DST <- lm(
  realvækst ~ DST_FTI,
  data = regData_DST
)

regData_DST$realvækst
summary(model_DST)

#Lav R^2 
#X = Forbrugertillid
#Y = Realvækst 

regData_DST$realvækst 

regData_DST$DST_FTI

# Beregn R² for DST-modellen
R2_DST <- kor_DST^2

round(R2_DST, 3)

R2_DI <- kor_DI^2

round(R2_DI, 3)


#BEREGN FEJLLED
library(dplyr)

#Find perioden og beregn fejlled
periode1 <- regData_DST %>%
  filter(kvartal >= "2000Q1" & kvartal <= "2026Q3")

periode1$forudsagt <- predict(model_DST, newdata = periode1)

periode1$residual <- periode1$realvækst - periode1$forudsagt

RSS_periode1 <- sum(periode1$residual^2)

RSS_periode1

sum(residuals(model_DST)^2)

sum(residuals(model_DI)^2)

View(periode1)

nrow(periode1)

#Plot fejlled 

periode1$aar <- as.numeric(substr(periode1$kvartal, 1, 4))

farver <- ifelse(
  periode1$aar < 2010, "steelblue",
  ifelse(
    periode1$aar < 2018, "darkorange",
    ifelse(
      periode1$aar < 2026, "seagreen",
      "purple"
    )
  )
)

plot(
  periode1$residual,
  type = "h",
  lwd = 2,
  col = farver,
  xaxt = "n",
  xlab = "År",
  ylab = "Fejlled",
  main = "Fejlled 2000Q1-2026Q3"
)


abline(h = 0, lty = 2)

axis(
  1,
  at = c(
    which(periode1$kvartal == "2000Q1"),
    which(periode1$kvartal == "2010Q1"),
    which(periode1$kvartal == "2018Q1"),
    which(periode1$kvartal == "2026Q1")
  ),
  labels = c("2000", "2010", "2018", "2026")
)

par(xpd = NA)

legend(
  "bottomleft",
  inset = c(0, -0.45),
  legend = c(
    "2000-2009",
    "2010-2017",
    "2018-2025",
    "2026"
  ),
  col = c(
    "steelblue",
    "darkorange",
    "seagreen",
    "purple"
  ),
  lwd = 2,
  bty = "n"
)

# ============================================================
#Besvarelse af 2.2
# ============================================================

#Dansk Industri
q4_2026_DI <- DI_FTI_data[
  DI_FTI_data$kvartal == "2026Q4",
]

q4_2026_DI

forudsigelse_DI_2026Q4 <- predict(
  linearregressionDI,
  newdata = q4_2026_DI
)

forudsigelse_DI_2026Q4

#Danmarks Statistik
q4_2026_DST <- DSTKvartalsData[
  DSTKvartalsData$kvartal == "2026Q4",
]

q4_2026_DST

forudsigelse_DST_2026Q4 <- predict(
  model_DST,
  newdata = q4_2026_DST
)

forudsigelse_DST_2026Q4

#Samlet
forudsigelser_2026Q4 <- data.frame(
  Indikator = c("DI-FTI", "DST-FTI"),
  Forudsagt_realvækst = c(
    forudsigelse_DI_2026Q4,
    forudsigelse_DST_2026Q4
  )
)

forudsigelser_2026Q4

#---------------------------
#Hvor ofte forbrugertilliden er faldet fra 3. til 4. kvartal
#---------------------------

# Hent 3. og 4. kvartal fra tidligere år
historik <- subset(DI_FTI_data, kvartal < "2026Q1")

q3 <- subset(historik, endsWith(kvartal, "Q3"))
q4 <- subset(historik, endsWith(kvartal, "Q4"))

q3$aar <- substr(q3$kvartal, 1, 4)
q4$aar <- substr(q4$kvartal, 1, 4)

# Sammenlign 3. og 4. kvartal for hvert år
sammenligning <- merge(
  q3[, c("aar", "DI_FTI")],
  q4[, c("aar", "DI_FTI")],
  by = "aar",
  suffixes = c("_Q3", "_Q4")
)

sammenligning <- subset(
  sammenligning,
  !is.na(DI_FTI_Q3) & !is.na(DI_FTI_Q4)
)

sammenligning$aendring <- sammenligning$DI_FTI_Q4 - sammenligning$DI_FTI_Q3

sammenligning
sum(sammenligning$aendring < 0)  # Antal år med fald
nrow(sammenligning)              # Antal år i sammenligningen

# Klargør data til grafen
grafdata <- sammenligning
grafdata$aar <- as.integer(grafdata$aar)
grafdata$fald <- grafdata$aendring < 0

antal_fald <- sum(grafdata$fald)
antal_aar <- nrow(grafdata)
andel_fald <- round(100 * antal_fald / antal_aar)

ggplot(grafdata, aes(x = aar, y = aendring, fill = fald)) +
  geom_col(width = 0.75) +
  geom_hline(yintercept = 0, colour = "grey30") +
  scale_fill_manual(
    values = c("TRUE" = "#C65D36", "FALSE" = "steelblue"),
    guide = "none"
  ) +
  scale_x_continuous(breaks = seq(2000, 2025, by = 5)) +
  labs(
    title = sprintf(
      "Forbrugertilliden faldt fra 3. til 4. kvartal i %d af %d år",
      antal_fald, antal_aar
    ),
    subtitle = sprintf(
      "Et fald i %d %% af årene. Søjler under nul viser fald i DI-FTI.",
      andel_fald
    ),
    x = "År",
    y = "Ændring i DI-FTI (point)",
    caption = "Kilde: Danmarks Statistik (FORV1) og egne beregninger af DI-FTI."
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(hjust = 0)
  )

# ============================================================
# OPGAVE 2.4
# ============================================================

# Nationalbankens forventede vækst i privatforbruget i 2026
NB_vaekst <- 1.8

# Faktiske forbrugstal
Q1_2026 <- forbrugData$forbrug[
  forbrugData$kvartal == "2026Q1"
]

Q2_2026 <- forbrugData$forbrug[
  forbrugData$kvartal == "2026Q2"
]

Q3_2026 <- forbrugData$forbrug[
  forbrugData$kvartal == "2026Q3"
]

Q4_2025 <- forbrugData$forbrug[
  forbrugData$kvartal == "2025Q4"
]

# Vores prognose for Q4 2026 baseret på DI-FTI
Q4_vaekst_DI_FTI <- as.numeric(forudsigelse_DI_2026Q4)
Q4_2026_DI_FTI <- Q4_2025 * (1 + Q4_vaekst_DI_FTI / 100)

# Samlet forbrug i 2025 og observeret forbrug i Q1-Q3 2026
forbrug_2025 <- sum(
  forbrugData$forbrug[forbrugData$kvartal %in% paste0("2025Q", 1:4)]
)
Q1_Q3_2026 <- Q1_2026 + Q2_2026 + Q3_2026

# Vores helårsprognose for 2026
forbrug_2026_DI_FTI <- Q1_Q3_2026 + Q4_2026_DI_FTI
vaekst_2026_DI_FTI <- (forbrug_2026_DI_FTI / forbrug_2025 - 1) * 100

# Sammenlign helårsvækst med helårsvækst
DI_vaekst <- 1.8

sammenligning_2_4 <- data.frame(
  Prognose = c("Vores model med DI-FTI", "Dansk Industri", "Nationalbanken"),
  Realvaekst_2026_pct = round(c(vaekst_2026_DI_FTI, DI_vaekst, NB_vaekst), 2)
)

sammenligning_2_4

# ============================================================
# OPGAVE 3.1 - MODELLENS FORUDSIGELSER
# ============================================================

# Koefficienter fra DI-modellen
b0_DI <- coef(linearregressionDI)[1]
b1_DI <- coef(linearregressionDI)[2]

# Koefficienter fra DST-modellen
b0_DST <- coef(model_DST)[1]
b1_DST <- coef(model_DST)[2]


# Beregn de forudsagte værdier manuelt
regData_DI$forudsagt <- b0_DI +
  b1_DI * regData_DI$DI_FTI

regData_DST$forudsagt <- b0_DST +
  b1_DST * regData_DST$DST_FTI


# Se resultaterne
head(regData_DI)
head(regData_DST)

#---------------------------
# Graf til opgave 3.1
#---------------------------

# Opgave 3.1 – Faktisk realvækst og modellernes estimater
library(ggplot2)

# Saml de kvartaler, der indgår i begge modeller
graf_31 <- merge(
  regData_DI[, c("kvartal", "realvækst", "forudsagt")],
  regData_DST[, c("kvartal", "forudsagt")],
  by = "kvartal",
  suffixes = c("_DI", "_DST")
)

graf_31 <- graf_31[order(graf_31$kvartal), ]

# Vælg etiketter til x-aksen og find analyseperioden
kvartaler <- unique(as.character(graf_31$kvartal))
akse_kvartaler <- kvartaler[seq(1, length(kvartaler), by = 20)]
start_kvartal <- head(kvartaler, 1)
slut_kvartal <- tail(kvartaler, 1)

# Lav ét panel for hver model
graf_paneler <- rbind(
  data.frame(
    kvartal = graf_31$kvartal,
    faktisk = graf_31$realvækst,
    estimeret = graf_31$forudsagt_DI,
    model = "DI-modellen"
  ),
  data.frame(
    kvartal = graf_31$kvartal,
    faktisk = graf_31$realvækst,
    estimeret = graf_31$forudsagt_DST,
    model = "DST-modellen"
  )
)

# Find kvartalerne med den laveste og højeste faktiske realvækst
udsving_kvartaler <- graf_31$kvartal[c(
  which.min(graf_31$realvækst),
  which.max(graf_31$realvækst)
)]

udsving <- graf_paneler[graf_paneler$kvartal %in% udsving_kvartaler, ]

# Beregn afstanden i procentpoint og placér etiketten midt på stregen
udsving$midtpunkt <- (udsving$faktisk + udsving$estimeret) / 2
udsving$etiket <- paste0(
  formatC(
    abs(udsving$faktisk - udsving$estimeret),
    format = "f",
    digits = 1,
    decimal.mark = ","
  ),
  " procentpoint"
)

ggplot(graf_paneler, aes(x = kvartal, group = 1)) +
  geom_hline(yintercept = 0, colour = "grey80") +
  geom_segment(
    data = udsving,
    aes(xend = kvartal, y = faktisk, yend = estimeret),
    colour = "grey45",
    linetype = "dashed",
    linewidth = 0.8
  ) +
  geom_line(
    aes(y = faktisk, colour = "Faktisk realvækst"),
    linewidth = 0.9
  ) +
  geom_line(
    aes(y = estimeret, colour = "Modellens estimat"),
    linewidth = 1.1
  ) +
  geom_point(
    data = udsving,
    aes(y = faktisk, colour = "Faktisk realvækst"),
    size = 3,
    show.legend = FALSE
  ) +
  geom_point(
    data = udsving,
    aes(y = estimeret, colour = "Modellens estimat"),
    size = 3,
    show.legend = FALSE
  ) +
  geom_label(
    data = udsving,
    aes(y = midtpunkt, label = etiket),
    nudge_x = 1.4,
    hjust = 0,
    size = 3.5,
    fill = "white",
    fontface = "bold",
    show.legend = FALSE
  ) +
  facet_wrap(~ model, ncol = 1) +
  scale_x_discrete(breaks = akse_kvartaler) +
  scale_colour_manual(
    breaks = c("Faktisk realvækst", "Modellens estimat"),
    values = c(
      "Faktisk realvækst" = "#333333",
      "Modellens estimat" = "#C85100"
    )
  ) +
  labs(
    title = "Begge modeller undervurderer de største udsving i forbrugsvæksten",
    subtitle = "Stiplede streger viser afstanden til estimatet ved højeste og laveste faktiske vækst",
    x = "Kvartal",
    y = "Årlig realvækst (%)",
    colour = NULL,
    caption = paste0(
      "Analyseperiode: ", start_kvartal, "–", slut_kvartal,
      "\nKilde: Danmarks Statistik, Dansk Industri og egne beregninger."
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

# ============================================================
# OPGAVE 3.2 - RESIDUALPLOT FOR DST-FTI
# ============================================================

# Residual = faktisk realvækst - forudsagt realvækst

library(ggplot2)

# Beregn fejlled og et glidende gennemsnit for én model
lav_fejldata <- function(data, modelnavn) {
  kvartal <- as.character(data$kvartal)
  
  # Giv hvert kvartal et nummer, så afstanden på x-aksen bliver korrekt
  aar <- as.integer(substr(kvartal, 1, 4))
  kvartalsnr <- as.integer(sub("^.*[QK]", "", kvartal))
  tid <- aar * 4 + kvartalsnr - 1
  
  fejl <- data$realvækst - data$forudsagt
  gyldig <- is.finite(tid) & is.finite(fejl)
  
  fejldata <- data.frame(
    tid = tid[gyldig],
    fejl = fejl[gyldig]
  )
  
  # Behold eventuelle huller, så gennemsnittet ikke hopper over et kvartal
  alle_kvartaler <- data.frame(
    tid = seq(min(fejldata$tid), max(fejldata$tid))
  )
  fejldata <- merge(alle_kvartaler, fejldata, by = "tid", all.x = TRUE)
  
  fejldata$gennemsnit <- as.numeric(
    stats::filter(fejldata$fejl, rep(1 / 4, 4), sides = 1)
  )
  fejldata$model <- modelnavn
  fejldata$retning <- ifelse(
    fejldata$fejl >= 0,
    "Modellen ligger for lavt",
    "Modellen ligger for højt"
  )
  
  fejldata
}

fejl_DI <- lav_fejldata(regData_DI, "DI-FTI")
fejl_DST <- lav_fejldata(regData_DST, "DST-FTI")
graf_32 <- rbind(fejl_DI, fejl_DST)

# Find perioden automatisk
kvartalstekst <- function(tid) {
  paste0(tid %/% 4, "Q", tid %% 4 + 1)
}

start_kvartal <- kvartalstekst(min(graf_32$tid))
slut_kvartal <- kvartalstekst(max(graf_32$tid))

# Vis årstal med fem års mellemrum på x-aksen
akse_aar <- seq(
  ceiling((min(graf_32$tid) / 4) / 5) * 5,
  floor(max(graf_32$tid) / 4),
  by = 5
)

ggplot(graf_32, aes(x = tid)) +
  geom_col(aes(y = fejl, fill = retning), width = 0.8, na.rm = TRUE) +
  geom_hline(yintercept = 0, colour = "grey45", linewidth = 0.45) +
  geom_line(
    aes(y = gennemsnit, colour = "Gennemsnit over fire kvartaler"),
    linewidth = 0.85,
    na.rm = TRUE
  ) +
  facet_wrap(~ model, ncol = 1) +
  scale_x_continuous(breaks = akse_aar * 4, labels = akse_aar) +
  scale_fill_manual(
    breaks = c("Modellen ligger for lavt", "Modellen ligger for højt"),
    values = c(
      "Modellen ligger for lavt" = "#2878A8",
      "Modellen ligger for højt" = "#D26932"
    )
  ) +
  scale_colour_manual(values = c("Gennemsnit over fire kvartaler" = "#222222")) +
  labs(
    title = "Hvornår rammer modellerne for højt eller for lavt?",
    subtitle = "Fejlled for hvert kvartal i DI- og DST-modellerne",
    x = "År",
    y = "Fejlled (procentpoint)",
    fill = NULL,
    colour = NULL,
    caption = paste0(
      "Analyseperiode: ", start_kvartal, "–", slut_kvartal,
      "\nKilde: Danmarks Statistik, Dansk Industri og egne beregninger."
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  )

# ------------------------------------------------------------
# DI-FTI
# ------------------------------------------------------------

# Beregn residualer
regData_DI$residual <- regData_DI$realvækst - regData_DI$forudsagt

# Farver
farver_DI <- ifelse(
  regData_DI$residual >= 0,
  "steelblue",
  "tomato"
)

# Plot
plot(
  regData_DI$forudsagt,
  regData_DI$residual,
  pch = 19,
  col = farver_DI,
  cex = 1,
  xlab = "Forudsagt realvækst (%)",
  ylab = "Residual",
  main = "Residualplot for DI-FTI"
)

# 0-linje
abline(
  h = 0,
  lty = 2,
  lwd = 2
)

# Forklaring
legend(
  "bottomleft",
  legend = c(
    "Faktisk vækst højere end forudsagt",
    "Faktisk vækst lavere end forudsagt"
  ),
  col = c("steelblue", "tomato"),
  pch = 19,
  bty = "n"
)


# ------------------------------------------------------------
# DST-FTI
# ------------------------------------------------------------

# Beregn residualer
regData_DST$residual <- regData_DST$realvækst - regData_DST$forudsagt

# Farver
farver_DST <- ifelse(
  regData_DST$residual >= 0,
  "steelblue",
  "tomato"
)

# Plot
plot(
  regData_DST$forudsagt,
  regData_DST$residual,
  pch = 19,
  col = farver_DST,
  cex = 1,
  xlab = "Forudsagt realvækst (%)",
  ylab = "Residual",
  main = "Residualplot for DST-FTI"
)

# 0-linje
abline(
  h = 0,
  lty = 2,
  lwd = 2
)

# Forklaring
legend(
  "bottomleft",
  legend = c(
    "Faktisk vækst højere end forudsagt",
    "Faktisk vækst lavere end forudsagt"
  ),
  col = c("steelblue", "tomato"),
  pch = 19,
  bty = "n"
)

# ============================================================
# OPGAVE 3.3 - RSS OG TSS
# ============================================================

# Beregn og gem residualerne i begge datasæt
regData_DI$residual <- regData_DI$realvækst - regData_DI$forudsagt
regData_DST$residual <- regData_DST$realvækst - regData_DST$forudsagt

# Tjek, hvor mange residualer der kan bruges
sum(is.finite(regData_DI$residual))
sum(is.finite(regData_DST$residual))

# RSS = summen af residualerne i anden

RSS_DI <- sum(
  regData_DI$residual^2,
  na.rm = TRUE
)

RSS_DST <- sum(
  regData_DST$residual^2,
  na.rm = TRUE
)

# TSS = samlet variation omkring gennemsnittet

TSS_DI <- sum(
  (regData_DI$realvækst -
     mean(regData_DI$realvækst, na.rm = TRUE))^2,
  na.rm = TRUE
)

TSS_DST <- sum(
  (regData_DST$realvækst -
     mean(regData_DST$realvækst, na.rm = TRUE))^2,
  na.rm = TRUE
)

# Se resultater
round(RSS_DI, 2)
round(TSS_DI, 2)

round(RSS_DST, 2)
round(TSS_DST, 2)

# ============================================================
# OPGAVE 3.4 - FORKLARINGSGRAD R^2
# ============================================================

R2_DI <- 1 - RSS_DI / TSS_DI
R2_DST <- 1 - RSS_DST / TSS_DST


round(R2_DI, 3)
round(R2_DST, 3)


# Samlet resultat
resultat_opgave3 <- data.frame(
  Model = c("DI-FTI", "DST-FTI"),
  RSS = round(c(RSS_DI, RSS_DST), 2),
  TSS = round(c(TSS_DI, TSS_DST), 2),
  R2 = round(c(R2_DI, R2_DST), 3)
)

resultat_opgave3

#---------------------------
# Graf til opgave 3.4
#---------------------------

library(ggplot2)

# Saml de kvartaler, hvor begge modeller har et estimat
grafdata <- merge(
  regData_DI[, c("kvartal", "realvækst", "forudsagt")],
  regData_DST[, c("kvartal", "forudsagt")],
  by = "kvartal",
  suffixes = c("_DI", "_DST")
)

grafdata <- subset(
  grafdata,
  !is.na(kvartal) &
    is.finite(realvækst) &
    is.finite(forudsagt_DI) &
    is.finite(forudsagt_DST)
)

# Beregn RSS og TSS på de samme kvartaler
stopifnot(nrow(grafdata) > 1, anyDuplicated(grafdata$kvartal) == 0)

RSS_DI_graf <- sum((grafdata$realvækst - grafdata$forudsagt_DI)^2)
RSS_DST_graf <- sum((grafdata$realvækst - grafdata$forudsagt_DST)^2)
TSS_graf <- sum((grafdata$realvækst - mean(grafdata$realvækst))^2)

stopifnot(TSS_graf > 0)

# R² er den forklarede andel
forklaret <- 1 - c(RSS_DI_graf, RSS_DST_graf) / TSS_graf
modeller <- c("DI-FTI", "DST-FTI")

andele <- rbind(
  data.frame(
    model = modeller,
    type = "Forklaret (R²)",
    andel = forklaret,
    midtpunkt = forklaret / 2
  ),
  data.frame(
    model = modeller,
    type = "Uforklaret",
    andel = 1 - forklaret,
    midtpunkt = forklaret + (1 - forklaret) / 2
  )
)

# Placér DI øverst og den forklarede andel til venstre
andele$model <- factor(andele$model, levels = c("DST-FTI", "DI-FTI"))
andele$type <- factor(andele$type, levels = c("Forklaret (R²)", "Uforklaret"))

andele$etiket <- paste0(
  formatC(100 * andele$andel, format = "f", digits = 1, decimal.mark = ","),
  " %"
)

periode <- range(as.character(grafdata$kvartal))

titel <- if (forklaret[1] > forklaret[2]) {
  "DI-FTI forklarer mere af variationen i realvæksten"
} else if (forklaret[2] > forklaret[1]) {
  "DST-FTI forklarer mere af variationen i realvæksten"
} else {
  "Modellerne forklarer lige meget af variationen i realvæksten"
}

ggplot(andele, aes(y = model)) +
  geom_col(
    aes(x = andel, fill = type),
    orientation = "y",
    position = position_stack(reverse = TRUE),
    width = 0.55
  ) +
  geom_text(
    aes(x = midtpunkt, label = etiket, colour = type),
    size = 5,
    fontface = "bold",
    show.legend = FALSE
  ) +
  scale_fill_manual(values = c(
    "Forklaret (R²)" = "#1F5FA8",
    "Uforklaret" = "#D6DCE5"
  )) +
  scale_colour_manual(values = c(
    "Forklaret (R²)" = "white",
    "Uforklaret" = "#243044"
  )) +
  scale_x_continuous(
    breaks = seq(0, 1, by = 0.25),
    labels = function(x) paste0(100 * x, " %"),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = titel,
    subtitle = "Årlig realvækst i husholdningernes forbrug",
    x = "Andel af den samlede variation",
    y = NULL,
    fill = NULL,
    caption = paste0(
      "Analyseperiode: ", periode[1], "–", periode[2],
      "\nKilde: Danmarks Statistik, Dansk Industri og egne beregninger."
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid = element_blank(),
    axis.line.x = element_line(colour = "grey75"),
    plot.title = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0)
  )

# ============================================================
#OPGAVE 4
# ============================================================
#Opgave 4.1 Illustration af forbrugertillid
# ============================================================

queryDST_1996 <- list(
  INDIKATOR = "Forbrugertillidsindikatoren",
  Tid = "*"
)

DSTRaw_1996 <- dst_get_data(
  "FORV1",
  query = queryDST_1996,
  parse_dst_tid = FALSE
)

# Behold perioden fra januar 1996 til i dag
DSTRaw_1996 <- DSTRaw_1996[
  DSTRaw_1996$TID >= "1996M01",
]

# Lav data i bredt format
DST_1996 <- data.frame(
  Variabel = "Forbrugertillidsindikatoren",
  t(DSTRaw_1996$value),
  check.names = FALSE
)

colnames(DST_1996)[-1] <- DSTRaw_1996$TID


# Omregn til kvartaler

# Hent datoerne
datoerDST_1996 <- colnames(DST_1996)[-1]

# Lav datasæt til kvartaler
DSTKvartal_1996 <- DST_1996

# Lav månedskolonnerne om til numeric
DSTKvartal_1996[, -1] <- lapply(
  DSTKvartal_1996[, -1],
  as.numeric
)

# Find år
aarDST_1996 <- substr(datoerDST_1996, 1, 4)

# Find måned
maanedDST_1996 <- as.numeric(
  substr(datoerDST_1996, 6, 7)
)

# Lav kvartalsnummer
kvartalDST_1996 <- (maanedDST_1996 - 1) %/% 3 + 1

# Lav kvartalsnavne
kvartalNavnDST_1996 <- paste0(
  aarDST_1996,
  "Q",
  kvartalDST_1996
)

# Beregn gennemsnittet for hvert kvartal
DSTkvartalsData_1996 <- sapply(
  unique(kvartalNavnDST_1996),
  function(x) {
    rowMeans(
      DSTKvartal_1996[, -1][
        , kvartalNavnDST_1996 == x,
        drop = FALSE
      ],
      na.rm = TRUE
    )
  }
)

# Lav det endelige kvartalsdatasæt
DSTKvartalsData_1996 <- data.frame(
  kvartal = unique(kvartalNavnDST_1996),
  DST_FTI = as.numeric(DSTkvartalsData_1996)
)

View(DSTKvartalsData_1996)

#Plot
par(xpd = FALSE)

plot(
  DSTKvartalsData_1996$DST_FTI,
  type = "l",
  lwd = 2,
  xaxt = "n",
  xlab = "År",
  ylab = "Forbrugertillidsindikator",
  main = "DST's forbrugertillidsindikator 1996 til i dag"
)

abline(h = 0, lty = 2)

aarPosDST_1996 <- seq(
  1,
  nrow(DSTKvartalsData_1996),
  by = 4
)

axis(
  1,
  at = aarPosDST_1996,
  labels = substr(
    DSTKvartalsData_1996$kvartal[aarPosDST_1996],
    1,
    4
  ),
  las = 2
)

#Find det højeste og laveste kvartal
DSTKvartalsData_1996[
  which.max(DSTKvartalsData_1996$DST_FTI),
]

DSTKvartalsData_1996[
  which.min(DSTKvartalsData_1996$DST_FTI),
]

# ============================================================
#Opgave 4.2
# ============================================================

library(dkstat)

# Opgave 4.2 – Gennemsnit for alle underspørgsmål

# Hent alle serier fra FORV1
forv1_42 <- dst_get_data(
  "FORV1",
  query = list(INDIKATOR = "*", Tid = "*"),
  parse_dst_tid = FALSE
)

# Lav månedsnavne som "2000M01" om til datoer
maanedstekst <- sub("M", "-", forv1_42$TID, fixed = TRUE)
forv1_42$dato <- as.Date(paste0(maanedstekst, "-01"))

# Find slutningen på det seneste fulde kvartal
seneste_maaned <- max(forv1_42$dato[is.finite(forv1_42$value)])
maaneder <- seq(as.Date("2000-01-01"), seneste_maaned, by = "month")
antal_fulde_maaneder <- (length(maaneder) %/% 3) * 3
maaneder <- maaneder[seq_len(antal_fulde_maaneder)]

# Find alle underspørgsmål i tabellen
spoergsmaal <- unique(as.character(forv1_42$INDIKATOR))
spoergsmaal <- spoergsmaal[
  !grepl("Forbrugertillidsindikatoren", spoergsmaal, fixed = TRUE)
]

resultat_42 <- data.frame(
  Spoergsmaal = spoergsmaal,
  Gennemsnit = NA_real_
)

# Gennemgå ét underspørgsmål ad gangen
for (i in seq_along(spoergsmaal)) {
  navn <- spoergsmaal[i]
  data_spg <- forv1_42[forv1_42$INDIKATOR == navn, ]
  
  # Hent værdierne i samme rækkefølge som analyseperiodens måneder
  placering <- match(maaneder, data_spg$dato)
  vaerdier <- data_spg$value[placering]
  
  # Spring spørgsmålet over, hvis en værdi mangler i perioden
  if (any(!is.finite(vaerdier))) {
    message("Udeladt på grund af manglende værdier: ", navn)
    next
  }
  
  # Læg tre måneder i hver kolonne og beregn kvartalsgennemsnittene
  kvartaler <- matrix(vaerdier, nrow = 3)
  kvartalsgennemsnit <- colMeans(kvartaler)
  
  # Gem ét gennemsnit for hele perioden
  resultat_42$Gennemsnit[i] <- mean(kvartalsgennemsnit)
}

# Vis kun de spørgsmål, der har et beregnet gennemsnit
resultat_42 <- resultat_42[!is.na(resultat_42$Gennemsnit), ]
resultat_42$Gennemsnit <- round(resultat_42$Gennemsnit, 1)

View(resultat_42)

# ============================================================
# Opgave 4.4
# ============================================================
# 30 simple lineære regressioner

library(dkstat)

# Metadata for kvartalsvise 15 forbrugsgrupper
forbrug15KvartalMeta <- dst_meta("NKHC021")

forbrug15KvartalMeta$variables
str(forbrug15KvartalMeta$values)

# Hent kvartalsdata for de 15 forbrugsgrupper
valgForbrug15Kvartal <- list(
  FORMAAAL = "*",
  PRISENHED = "2020-priser, kædede værdier",
  SÆSON = "Sæsonkorrigeret",
  Tid = "*"
)

forbrug15KvartalRaw <- dst_get_data(
  "NKHC021",
  query = valgForbrug15Kvartal,
  parse_dst_tid = FALSE
)

unique(forbrug15KvartalRaw$PRISENHED)

# Behold perioden 1999K1 til 2026K3
forbrug15KvartalRaw <- forbrug15KvartalRaw[
  forbrug15KvartalRaw$TID >= "1999K1" &
    forbrug15KvartalRaw$TID <= "2026K3",
]

# Fjern kategorien "I alt"
forbrug15Kvartal <- forbrug15KvartalRaw[
  forbrug15KvartalRaw$FORMAAAL != "CPT I alt",
]

# Fjern koderne foran forbrugsgrupperne
forbrug15Kvartal$FORMAAAL <- sub(
  "^[A-Z]{3} ",
  "",
  forbrug15Kvartal$FORMAAAL
)

View(forbrug15Kvartal)

# Kontroller at der er 15 grupper
length(unique(forbrug15Kvartal$FORMAAAL))

# Beregn årlig realvækst for hver af de 15 forbrugsgrupper

# Sorter efter forbrugsgruppe og tid
forbrug15Kvartal <- forbrug15Kvartal[
  order(forbrug15Kvartal$FORMAAAL, forbrug15Kvartal$TID),
]

# Lav kolonne til årlig realvækst
forbrug15Kvartal$realvaekst <- NA

# Find de 15 forbrugsgrupper
forbrugsgrupper <- unique(forbrug15Kvartal$FORMAAAL)

for (gruppe in forbrugsgrupper) {
  
  dataGruppe <- forbrug15Kvartal[
    forbrug15Kvartal$FORMAAAL == gruppe,
  ]
  
  dataGruppe$realvaekst[5:nrow(dataGruppe)] <-
    (
      dataGruppe$value[5:nrow(dataGruppe)] /
        dataGruppe$value[1:(nrow(dataGruppe) - 4)]
      - 1
    ) * 100
  
  forbrug15Kvartal$realvaekst[
    forbrug15Kvartal$FORMAAAL == gruppe
  ] <- dataGruppe$realvaekst
}

View(forbrug15Kvartal)

# Behold perioden til regressionerne

forbrug15Regression <- forbrug15Kvartal[
  forbrug15Kvartal$TID >= "2000K1" &
    forbrug15Kvartal$TID <= "2026K3",
]

# Ændr K til Q så kvartalsnavnene matcher DI og DST

forbrug15Regression$kvartal <- gsub(
  "K",
  "Q",
  forbrug15Regression$TID
)

# Tilføj DI's forbrugertillidsindikator

forbrug15Regression$DI_FTI <- DI_FTI_data$DI_FTI[
  match(
    forbrug15Regression$kvartal,
    DI_FTI_data$kvartal
  )
]

# Tilføj DST's forbrugertillidsindikator

forbrug15Regression$DST_FTI <- DSTKvartalsData$DST_FTI[
  match(
    forbrug15Regression$kvartal,
    DSTKvartalsData$kvartal
  )
]

View(forbrug15Regression)

# Kontroller om der mangler DI- eller DST-værdier

sum(is.na(forbrug15Regression$DI_FTI))
sum(is.na(forbrug15Regression$DST_FTI))

# 30 simple lineære regressioner med loop
# Find de 15 forbrugsgrupper
forbrugsgrupper <- unique(forbrug15Regression$FORMAAAL)

# Lav tomme lister til resultaterne
summary_DI <- list()
summary_DST <- list()

# Loopet
for (i in 1:length(forbrugsgrupper)) {
  
  gruppe <- forbrugsgrupper[i]
  
  dataGruppe <- forbrug15Regression[
    forbrug15Regression$FORMAAAL == gruppe,
  ]
  
  model_DI_4_4 <- lm(
    realvaekst ~ DI_FTI,
    data = dataGruppe
  )
  
  model_DST_4_4 <- lm(
    realvaekst ~ DST_FTI,
    data = dataGruppe
  )
  
  summary_DI[[i]] <- summary(model_DI_4_4)
  
  summary_DST[[i]] <- summary(model_DST_4_4)
}

# Sæt navn på hver regression
names(summary_DI) <- forbrugsgrupper
names(summary_DST) <- forbrugsgrupper

# Kontroller at der er 15 i hver liste
length(summary_DI)
length(summary_DST)

# Saml resultaterne fra de 30 regressioner
resultater4_4 <- data.frame(
  FORMAAAL = forbrugsgrupper,
  DI_koefficient = NA,
  DI_pvaerdi = NA,
  DI_R2 = NA,
  DST_koefficient = NA,
  DST_pvaerdi = NA,
  DST_R2 = NA
)

# Udfyld tabellen med loop
for (i in 1:length(forbrugsgrupper)) {
  
  # DI
  resultater4_4$DI_koefficient[i] <-
    summary_DI[[i]]$coefficients["DI_FTI", "Estimate"]
  
  resultater4_4$DI_pvaerdi[i] <-
    summary_DI[[i]]$coefficients["DI_FTI", "Pr(>|t|)"]
  
  resultater4_4$DI_R2[i] <-
    summary_DI[[i]]$r.squared
  
  # DST
  resultater4_4$DST_koefficient[i] <-
    summary_DST[[i]]$coefficients["DST_FTI", "Estimate"]
  
  resultater4_4$DST_pvaerdi[i] <-
    summary_DST[[i]]$coefficients["DST_FTI", "Pr(>|t|)"]
  
  resultater4_4$DST_R2[i] <-
    summary_DST[[i]]$r.squared
}

View(resultater4_4)

# Sorter efter DI's forklaringsgrad
resultater4_4[
  order(resultater4_4$DI_R2, decreasing = TRUE),
]

# Sorter efter DST's forklaringsgrad
resultater4_4[
  order(resultater4_4$DST_R2, decreasing = TRUE),
]

# ============================================================
# Opgave 4.3
# ============================================================
library(dkstat)

# Find grupper med p < 0,05 for mindst én indikator
grupper_4_3 <- subset(
  resultater4_4,
  DI_pvaerdi < 0.05 | DST_pvaerdi < 0.05
)$FORMAAAL

# Hent årsforbruget i løbende priser, mio. kr.
forbrug_4_3 <- dst_get_data(
  "NAHC021",
  query = list(
    FORMAAAL = "*",
    PRISENHED = "Løbende priser",
    Tid = c("2020", "2025")
  ),
  parse_dst_tid = FALSE
)

# Fjern koderne foran navnene, så de matcher opgave 4.4
forbrug_4_3$FORMAAAL <- sub("^[A-Z]{3} ", "", forbrug_4_3$FORMAAAL)
forbrug_4_3 <- subset(forbrug_4_3, FORMAAAL %in% grupper_4_3)

# Sæt 2020 og 2025 på samme række for hver gruppe
forbrug_2020 <- subset(forbrug_4_3, TID == "2020", c(FORMAAAL, value))
forbrug_2025 <- subset(forbrug_4_3, TID == "2025", c(FORMAAAL, value))

names(forbrug_2020)[2] <- "forbrug2020"
names(forbrug_2025)[2] <- "forbrug2025"

resultat_4_3 <- merge(forbrug_2020, forbrug_2025, by = "FORMAAAL")

# Beregn stigning i procent
resultat_4_3$stigning_pct <-
  100 * (resultat_4_3$forbrug2025 / resultat_4_3$forbrug2020 - 1)

View(resultat_4_3[
  order(-resultat_4_3$stigning_pct),
  c("FORMAAAL", "stigning_pct")
])

#-----------------
# Find hvad brugte husholdningerne flest penge på i 2025 og 2026?
#-----------------

# Hent forbruget i 1.-3. kvartal 2026 i løbende priser, mio. kr.
forbrug_2026_kvartal <- dst_get_data(
  "NKHC021",
  query = list(
    FORMAAAL = "*",
    PRISENHED = "Løbende priser",
    SÆSON = "Sæsonkorrigeret",
    Tid = c("2026K1", "2026K2", "2026K3")
  ),
  parse_dst_tid = FALSE
)

# Behold de samme 11 forbrugsgrupper som i helårstallene
forbrug_2026_kvartal$FORMAAAL <- sub(
  "^[A-Z]{3} ", "", forbrug_2026_kvartal$FORMAAAL
)

forbrug_2026_kvartal <- subset(
  forbrug_2026_kvartal,
  FORMAAAL %in% grupper_4_3
)

# Læg de tre kvartaler sammen for hver gruppe
forbrug_2026 <- aggregate(
  value ~ FORMAAAL,
  data = forbrug_2026_kvartal,
  FUN = sum
)
names(forbrug_2026)[2] <- "forbrug2026_K1_K3"

# Tabel 1: Hele 2025
tabel_2025 <- forbrug_2025

tabel_2025$Andel_pct <-
  100 * tabel_2025$forbrug2025 / sum(tabel_2025$forbrug2025)

tabel_2025 <- tabel_2025[
  order(-tabel_2025$Andel_pct),
  c("FORMAAAL", "Andel_pct")
]
tabel_2025$Andel_pct <- round(tabel_2025$Andel_pct, 2)

# Tabel 2: 1.-3. kvartal 2026, sæsonkorrigeret
tabel_2026 <- forbrug_2026

tabel_2026$Andel_pct <-
  100 * tabel_2026$forbrug2026_K1_K3 / sum(tabel_2026$forbrug2026_K1_K3)

tabel_2026 <- tabel_2026[
  order(-tabel_2026$Andel_pct),
  c("FORMAAAL", "Andel_pct")
]
tabel_2026$Andel_pct <- round(tabel_2026$Andel_pct, 2)

View(tabel_2025)
View(tabel_2026)

# ============================================================
# OPGAVE 5
# ============================================================

library(stringr)
library(dplyr)
library(eurostat)
library(ggplot2)
library(restatapi)

allTabs <- get_eurostat_toc()

# søg efter husholdningernes forbrug
forbrugTabs <- allTabs |> filter(str_detect(title,regex("household final consumption expenditure",ignore_case=T)))

forbrugTabs

# undersøg relevant tabel
tab1="namq_10_fcs"
meta1 <- get_eurostat_dsd(tab1)

unique(meta1$concept)
names(meta1)

freqM <- meta1 |> filter(concept=="freq")
freqM

unitM <- meta1 |> filter(concept=="unit")
unitM

itemM <- meta1 |> filter(concept=="na_item")
itemM

sadjM <- meta1 |> filter(concept=="s_adj")
sadjM

geoM <- meta1 |> filter(concept=="geo")
geoM

# ============================================================
# Opgave 5.1
# ============================================================
library(stringr)
library(dplyr)
library(eurostat)
library(ggplot2)
library(restatapi)

# 1. Vælg lande
lande <- c("DK", "BE", "NL", "SE", "AT",
           "DE", "FR", "IT", "ES")


# 2. Hent nyeste data fra Eurostat
df51 <- get_eurostat(
  "namq_10_fcs",
  time_format = "num",
  cache = FALSE
)


# 3. Filtrer data fra 2000Q1 til 2026Q3
df51 <- df51 |> filter(
  geo %in% lande,
  freq == "Q",
  na_item == "P31_S14",
  unit == "CLV_PCH_SM",
  s_adj == "SCA",
  TIME_PERIOD >= 2000,
  TIME_PERIOD <= 2026.5
)

View(df51)


# 4. Kontroller data
unique(df51$geo)
min(df51$TIME_PERIOD)
max(df51$TIME_PERIOD)
sum(is.na(df51$values))
table(df51$geo)

# Kontroller hvilke lande der har data for 2026Q3
table(df51$geo[df51$TIME_PERIOD == 2026.5])


# 5. Tilføj landenavne
df51 <- df51 |> mutate(land = case_when(
  geo == "DK" ~ "Danmark",
  geo == "BE" ~ "Belgien",
  geo == "NL" ~ "Holland",
  geo == "SE" ~ "Sverige",
  geo == "AT" ~ "Østrig",
  geo == "DE" ~ "Tyskland",
  geo == "FR" ~ "Frankrig",
  geo == "IT" ~ "Italien",
  geo == "ES" ~ "Spanien"
))


# 6. Lav kvartaler
df51$aar <- floor(df51$TIME_PERIOD)

df51$kvartal_nr <- round(
  (df51$TIME_PERIOD - df51$aar) * 4
) + 1

df51$kvartal <- paste0(
  df51$aar, "Q", df51$kvartal_nr
)


# 7. Lav endeligt datasæt
opgave51 <- df51 |> select(
  land,
  kvartal,
  realvaekst = values
)

View(opgave51)


# 8. Sorter kvartaler kronologisk
kvartaler <- sort(unique(opgave51$kvartal))

opgave51$kvartal <- factor(
  opgave51$kvartal,
  levels = kvartaler
)


# 9. Vis hvert ottende kvartal på x-aksen
x_labels <- kvartaler[
  seq(1, length(kvartaler), by = 8)
]


# 10. Lav graf
graf <- ggplot(
  opgave51,
  aes(
    x = kvartal,
    y = realvaekst,
    group = land,
    color = land
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  geom_line(linewidth = 0.5) +
  scale_x_discrete(breaks = x_labels) +
  labs(
    title = "Kvartalsvis årlig realvækst i husholdningernes forbrug",
    subtitle = paste("2000Q1 -", tail(kvartaler, 1)),
    x = "Kvartal",
    y = "Årlig realvækst (%)",
    color = "Land",
    caption = "Kilde: Eurostat, namq_10_fcs"
  ) +
  theme_minimal()


# 11. Vis graf
print(graf)


# GRAF FOR HVERT LAND

# 10. Lav én graf pr. land med fælles akser
graf <- ggplot(df51, aes(x = TIME_PERIOD, y = values)) +
  annotate(
    "rect",
    xmin = 2020, xmax = 2022,
    ymin = -Inf, ymax = Inf,
    fill = "#E5EDF5"
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey45") +
  geom_line(aes(colour = land), linewidth = 0.6, na.rm = TRUE) +
  scale_colour_discrete(
    limits = c(
      "Belgien", "Danmark", "Frankrig", "Holland", "Italien",
      "Spanien", "Sverige", "Tyskland", "Østrig"
    ),
    guide = "none"
  ) +
  facet_wrap(~ land, ncol = 3) +
  scale_x_continuous(breaks = seq(2000, 2025, by = 5)) +
  labs(
    title = "Forbruget faldt i alle ni lande i 2. kvartal 2020",
    subtitle = "Husholdningernes forbrug, 2000K1–2026K3",
    x = "År",
    y = "Årlig realvækst (%)",
    caption = paste(
      "Skygge: 2020K1–2022K1. Østrigs seneste observation er 2026K2.",
      "Kilde: Eurostat, namq_10_fcs.",
      sep = "\n"
    )
  ) +
  theme_minimal()

# 11. Vis grafen
print(graf)

# ============================================================
#Opgave 5.2 – Højeste kvartalsvise årlige realvækst
# ============================================================

#Beregn gennemsnitlig realvækst pr kland
gennemsnit52 <- opgave51 |> group_by(land) |> summarise(gennemsnit=mean(realvaekst))

gennemsnit52 <- gennemsnit52 |> arrange(desc(gennemsnit))

gennemsnit52$gennemsnit <- round(gennemsnit52$gennemsnit,2)

gennemsnit52

# landet med højest gennemsnit
gennemsnit52[1,]

#Lave til en DF
tabel52 <- gennemsnit52

names(tabel52) <- c("Land","Gennemsnitlig realvækst")

View(tabel52)

#Simpel graf

ggplot(gennemsnit52,aes(x=reorder(land,gennemsnit),y=gennemsnit))+
  geom_col()+
  geom_text(aes(label=round(gennemsnit,2)),
            hjust=-0.1,
            size=4)+
  coord_flip()+
  labs(
    title="Gennemsnitlig kvartalsvis årlig realvækst",
    x="Land",
    y="Gennemsnitlig realvækst (%)",
    caption="Kilde: Eurostat, namq_10_fcs"
  )+
  ylim(0,max(gennemsnit52$gennemsnit)+0.3)+
  theme_minimal()

# ============================================================
# Opgave 5.3
# ============================================================

# vi definerer coronaperioden
corona <- c("2020Q1","2020Q2","2020Q3","2020Q4","2021Q1","2021Q2","2021Q3","2021Q4","2022Q1")

# fjern coronaperioden
uden_corona <- opgave51 |> filter(!kvartal %in% corona)

# gennemsnit med corona
med_corona <- opgave51 |> group_by(land) |> summarise(med_corona=mean(realvaekst))

# gennemsnit uden corona
uden_corona_gns <- uden_corona |> group_by(land) |> summarise(uden_corona=mean(realvaekst))

# saml resultater
corona_effekt <- merge(med_corona,uden_corona_gns,by="land")

# beregn forskellen
corona_effekt <- corona_effekt |> mutate(forskel=uden_corona-med_corona, absolut_forskel=abs(forskel))

# sorter efter størst effekt
corona_effekt <- corona_effekt |> arrange(desc(absolut_forskel))

# afrund
corona_effekt$med_corona <- round(corona_effekt$med_corona,2)
corona_effekt$uden_corona <- round(corona_effekt$uden_corona,2)
corona_effekt$forskel <- round(corona_effekt$forskel,2)
corona_effekt$absolut_forskel <- round(corona_effekt$absolut_forskel,2)

View(corona_effekt)

# landet med størst effekt
corona_effekt[1,]


#Graf

ggplot(corona_effekt, aes(x = reorder(land, forskel), y = forskel)) +
  geom_col() +
  geom_text(aes(label = round(forskel, 2)), hjust = -0.1) +
  coord_flip() +
  ylim(min(corona_effekt$forskel) - 0.1, max(corona_effekt$forskel) + 0.1) +
  labs(
    title = "Coronakrisens effekt på gennemsnitlig årlig realvækst",
    subtitle = "Forskel mellem gennemsnit med og uden coronaperioden",
    x = "Land",
    y = "Forskel i procentpoint",
    caption = "Kilde: Eurostat, namq_10_fcs"
  ) +
  theme_minimal()

# ============================================================
# Opgave 5.4
# ============================================================


# lav liste med landekoder
europa <- geoM |> filter(!code %in% c("EU27_2020","EA","EA21","EA20","EA19","EA12")) |> pull(code)

europa

# hent data
df54 <- get_eurostat("namq_10_fcs",time_format="num")

# filtrer relevante data fra 2020 og frem
df54 <- df54 |> filter(geo %in% europa,freq=="Q",na_item=="P31_S14",unit=="CLV_PCH_SM",s_adj=="SCA",TIME_PERIOD>=2020)

View(df54)

# kontroller data
unique(df54$geo)
table(df54$geo)
sum(is.na(df54$values))
min(df54$TIME_PERIOD)
max(df54$TIME_PERIOD)

# hvilke lande mangler helt?
setdiff(europa,unique(df54$geo))

# antal observationer pr. land
antal54 <- df54 |> count(geo)

antal54

# hvor mange kvartaler har landet med flest observationer?
max(antal54$n)

# hvilke lande har ikke fuld dækning?
antal54 |> filter(n<max(n))

# behold kun lande med fuld dækning
fulde_lande54 <- antal54 |> filter(n==max(n)) |> pull(geo)
df54 <- df54 |> filter(geo %in% fulde_lande54)

# kontroller igen
table(df54$geo)
sum(is.na(df54$values))

# find nyeste kvartal
nyeste_tid54 <- max(df54$TIME_PERIOD)
nyeste_aar54 <- floor(nyeste_tid54)
nyeste_kvartal_nr54 <- round((nyeste_tid54-nyeste_aar54)*4)+1
nyeste_kvartal54 <- paste0(nyeste_aar54,"Q",nyeste_kvartal_nr54)

nyeste_kvartal54

# gennemsnit pr. land
gennemsnit54 <- df54 |> group_by(geo) |> summarise(gennemsnit=mean(values))

# få landenavne fra metadata
landenavne <- geoM |> select(code,name)
gennemsnit54 <- gennemsnit54 |> left_join(landenavne,by=c("geo"="code"))

# sorter fra laveste til højeste
gennemsnit54 <- gennemsnit54 |> arrange(gennemsnit)
gennemsnit54$gennemsnit <- round(gennemsnit54$gennemsnit,2)

gennemsnit54

# landet med lavest gennemsnit
gennemsnit54[1,]

# de 10 lande med lavest gennemsnit
laveste10 <- gennemsnit54 |> slice(1:10)

laveste10

# graf
ggplot(laveste10,aes(x=reorder(name,gennemsnit),y=gennemsnit))+
  geom_col()+
  coord_flip()+
  geom_hline(yintercept=0,linetype="dashed")+
  geom_text(aes(label=gennemsnit),hjust=-0.1)+
  labs(
    title="Laveste gennemsnitlige realvækst i husholdningernes forbrug",
    subtitle=paste0("2020Q1 - ",nyeste_kvartal54),
    x="Land",
    y="Gennemsnitlig årlig realvækst (%)",
    caption="Kilde: Eurostat, namq_10_fcs"
  )+
  theme_minimal()

# Sorter data kronologisk
df54 <- df54 |> arrange(geo, TIME_PERIOD)

# Beregn gennemsnitlig ændring i realvæksten
fald54 <- df54 |>
  group_by(geo) |>
  summarise(
    gennemsnitligt_fald = mean(diff(values))
  )

# Tilføj landenavne
fald54 <- fald54 |>
  left_join(landenavne, by = c("geo" = "code"))

# Sorter efter største fald
fald54 <- fald54 |> arrange(gennemsnitligt_fald)

# Afrund
fald54$gennemsnitligt_fald <- round(
  fald54$gennemsnitligt_fald, 2
)

View(fald54)

# De 10 lande med størst fald
fald10 <- head(fald54, 10)

fald10
# 1. Realvækst i 2020K1
start54 <- df54 |>
  filter(TIME_PERIOD == 2020) |>
  select(geo, values)

names(start54)[2] <- "start2020"

# 2. Realvækst i 2026K3
slut54 <- df54 |>
  filter(TIME_PERIOD == 2026.5) |>
  select(geo, values)

names(slut54)[2] <- "slut2026"

# 3. Saml de to kvartaler
forskel54 <- merge(start54, slut54, by = "geo")

# 4. Beregn forskellen i procentpoint
forskel54$forskel <- forskel54$slut2026 - forskel54$start2020

# 5. Tilføj landenavne
forskel54 <- forskel54 |>
  left_join(landenavne, by = c("geo" = "code"))

# 6. Sorter efter største fald
forskel54 <- forskel54 |> arrange(forskel)

# 7. Afrund tallene
forskel54$forskel <- round(forskel54$forskel, 2)

# 8. Vis alle lande
View(forskel54)

# 9. De 10 lande med laveste ændring
forskel10 <- head(forskel54, 10)

forskel10