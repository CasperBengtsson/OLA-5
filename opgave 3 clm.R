# =============================================================
# Opgave 3 - Spørgeskema og Cumulative Link Models
# Data: regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv
# Vi bruger regnskabsåret 2020 (flest virksomheder har tal for 2020;
# 2021 har kun ca. 500 virksomheder med regnskab).
# =============================================================

library(ordinal)

# -------------------------------------------------------------
# 0. Indlæs data
# -------------------------------------------------------------
# Filen er semikolon-separeret, bruger komma som decimaltegn
# og er gemt i latin1 (derfor fileEncoding).
# Ret stien, så den passer til hvor filen ligger på din computer.
fil <- "C:/Users/helen/Downloads/regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv"

d <- read.csv(fil, sep = ";", dec = ",", fileEncoding = "latin1",
              check.names = FALSE, stringsAsFactors = FALSE)

dim(d)   # ca. 4484 virksomheder og 228 kolonner

# Lille hjælpefunktion: find en kolonne ud fra en del af dens navn
# (så vi slipper for at skrive æ/ø/å i kolonnenavnene)
kol <- function(tekst) d[[grep(tekst, names(d), fixed = TRUE)[1]]]

# -------------------------------------------------------------
# 1. Gør svarvariablen klar (ordnet faktor)
# -------------------------------------------------------------
svar_raw <- trimws(d[[1]])   # spørgsmålet er første kolonne
table(svar_raw)

# Rådata har både "Dårlig" og "Dårlige" -> slås sammen.
# "Ved ikke" er ikke en del af skalaen -> sættes til NA.
# Vi koder først til tal 1-5 (så vi undgår æ/ø/å-problemer),
# og sætter derefter pæne labels på.
svar_tal <- rep(NA, nrow(d))
svar_tal[grepl("^Meget d", svar_raw)]                    <- 1  # Meget dårlige
svar_tal[grepl("^D", svar_raw)]                          <- 2  # Dårlig / Dårlige
svar_tal[svar_raw == "Neutrale"]                         <- 3
svar_tal[svar_raw == "Gode"]                             <- 4
svar_tal[svar_raw == "Meget gode"]                       <- 5

niveauer <- c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode")
d$svar <- factor(svar_tal, levels = 1:5, labels = niveauer, ordered = TRUE)

table(d$svar, useNA = "ifany")   # tjek: 90 / 357 / 800 / 1971 / 1215 / NA = 51

# =============================================================
# OPGAVE 3.1 - Illustration af fordelingen af svarene
# =============================================================
antal  <- table(d$svar)                   # "Ved ikke" er udeladt
andel  <- 100 * antal / sum(antal)

farver <- c("#b2182b", "#ef8a62", "#bdbdbd", "#67a9cf", "#2166ac")  # rød -> grå -> blå

par(mar = c(5, 4, 4, 1))
bp <- barplot(andel, col = farver, ylim = c(0, max(andel) * 1.15),
              ylab = "Andel af virksomheder (%)",
              main = "Hvordan ser du mulighederne for at låne penge til din virksomhed?",
              cex.main = 0.95)
text(bp, andel, labels = paste0(round(andel), "%\n(n=", antal, ")"),
     pos = 3, cex = 0.8)
mtext(paste0("N = ", sum(antal), " virksomheder (", sum(is.na(d$svar)),
             " 'Ved ikke' udeladt)"), side = 1, line = 3, cex = 0.8)

# =============================================================
# OPGAVE 3.2 - Cumulative Link Model
# =============================================================
# Forklarende variable - inspireret af DI's "Historisk nemt at låne penge"
# (2019), tabel 2: DI finder at balance (aktiver i alt, logaritme),
# afkastningsgrad og soliditetsgrad er signifikante, mens antal ansatte
# og geografisk placering ikke er. Geografi findes ikke i vores data
# (anonymiseret), og vi har kun ét år, så der er ingen årsdummies.
# Vi tilføjer alder og branche som ekstra kontrolvariable.

d$balance    <- kol("Balance 2020")              # samlede aktiver, 1.000 kr
d$soliditet  <- kol("Soliditetsgrad 2020")       # egenkapital / aktiver, %
d$afkast     <- kol("Afkastningsgrad 2020")      # overskud / aktiver, %
d$ansatte    <- kol("Antal ansatte Cvr-nr.")

# Virksomhedens alder i 2020 (Etableringsdato har formatet dd-mm-åååå)
etab_aar  <- as.numeric(substr(kol("Etableringsdato"), 7, 10))
d$alder   <- 2020 - etab_aar

# Branche ud fra de to første cifre i branchekoden (DB07)
kode2 <- kol("Branchekode prim") %/% 10000
d$branche <- "Andet"
d$branche[kode2 >= 10 & kode2 <= 33] <- "Industri"
d$branche[kode2 >= 41 & kode2 <= 43] <- "Byggeri"
d$branche[kode2 >= 49 & kode2 <= 53] <- "Transport"
d$branche <- factor(d$branche, levels = c("Industri", "Byggeri", "Transport", "Andet"))
table(d$branche)

# Balance og ansatte er meget skæve (få meget store virksomheder),
# så vi bruger log(). Så betyder koefficienten "effekt af en %-vis stigning".
d$log_balance <- log(d$balance)
d$log_ansatte <- log(d$ansatte)

# Et datasæt kun med komplette rækker, så alle modeller bruger
# præcis de samme virksomheder (nødvendigt for at kunne sammenligne dem)
md <- na.omit(d[, c("svar", "log_balance", "soliditet", "afkast",
                    "log_ansatte", "alder", "branche")])
nrow(md)   # ca. 4423

# --- Fuld model ------------------------------------------------
m_fuld <- clm(svar ~ log_balance + soliditet + afkast + log_ansatte + alder + branche,
              data = md, link = "logit")
summary(m_fuld)

# Hvilke variable bidrager? Likelihood-ratio-test for at fjerne hver variabel
drop1(m_fuld, test = "Chisq")

# --- Reduceret model -----------------------------------------
# Kun de variable der var signifikante i drop1()
m_red <- clm(svar ~ log_balance + log_ansatte + alder, data = md, link = "logit")
summary(m_red)

# Til sammenligning: DI's endelige model (balance, afkast, soliditet)
m_di <- clm(svar ~ log_balance + afkast + soliditet, data = md, link = "logit")
summary(m_di)

# Er den reducerede model lige så god som den fulde? (stor p-værdi = ja)
anova(m_red, m_fuld)
AIC(m_fuld, m_red, m_di)

# Antagelsen om proportional odds (samme hældning ved alle tærskler).
# Stor p-værdi = ingen tegn på brud på antagelsen.
nominal_test(m_red)

# Odds ratios med 95%-konfidensintervaller
exp(cbind(OR = m_red$beta, confint(m_red)))

# Fortolkning med forudsagte sandsynligheder:
# typisk virksomhed (median ansatte) med lille vs. stor balance
ny <- data.frame(log_balance = log(c(3000, 12000, 50000)),
                 log_ansatte = median(md$log_ansatte))
forudsagt <- predict(m_red, newdata = ny, type = "prob")$fit
rownames(forudsagt) <- c("Balance 3 mio.", "Balance 12 mio.", "Balance 50 mio.")
round(100 * forudsagt, 1)

# =============================================================
# OPGAVE 3.3 - Illustration af en forklarende variabel og svaret
# =============================================================
# Vi deler virksomhederne i fire lige store grupper efter balance
# (kvartiler) og viser svarfordelingen i hver gruppe som 100%-søjler.

md$balance_kr <- exp(md$log_balance)   # tilbage til 1.000 kr
graenser <- quantile(md$balance_kr, probs = c(0, .25, .5, .75, 1))
md$balance_gruppe <- cut(md$balance_kr, breaks = graenser, include.lowest = TRUE,
                         labels = c("Mindste 25%\n(< 5,5 mio.)",
                                    "25-50%\n(5,5-13 mio.)",
                                    "50-75%\n(13-37 mio.)",
                                    "Største 25%\n(> 37 mio.)"))

tab   <- table(md$balance_gruppe, md$svar)
pct   <- 100 * prop.table(tab, margin = 1)   # andele inden for hver gruppe
round(pct, 1)

# Ekstra plads i bunden (mar[1] = 8) til forklaringen under figuren.
# xpd = TRUE tillader at tegne uden for selve plotområdet.
par(mar = c(8, 9, 4, 1), xpd = TRUE)
bp <- barplot(t(pct), horiz = TRUE, col = farver, las = 1, border = "white",
              xlab = "Andel af virksomheder (%)",
              main = "Lånemuligheder fordelt på virksomhedens størrelse (balance 2020)",
              cex.main = 0.95, cex.names = 0.8)
# Forklaringen i 3 kolonner (2 rækker), så den ikke bliver skåret af i siderne
legend("bottom", inset = c(0, -0.45), legend = niveauer, fill = farver,
       ncol = 3, bty = "n", cex = 0.8)

# Skriv procenterne inde i søjlerne (kun hvis de fylder >= 5%)
midt <- t(apply(pct, 1, cumsum)) - pct / 2
for (i in 1:nrow(pct)) {
  vis <- pct[i, ] >= 5
  text(midt[i, vis], bp[i], paste0(round(pct[i, vis]), "%"), cex = 0.75)
}
par(xpd = FALSE)

# -------------------------------------------------------------
# 3.3 (DI-stil) - som figuren på side 6 i "Historisk nemt at låne penge"
# -------------------------------------------------------------
# DI vender figuren om: de deler virksomhederne i tre svargrupper
# (positiv / neutral / negativ) og viser GENNEMSNITTET af en forklarende
# variabel i hver gruppe - for hvert regnskabsår.

# Tre svargrupper ud fra tal-koderne 1-5 (NA = "Ved ikke")
svar_kode <- as.numeric(d$svar)
d$gruppe <- NA
d$gruppe[svar_kode >= 4] <- "Positiv"   # Gode / Meget gode
d$gruppe[svar_kode == 3] <- "Neutral"
d$gruppe[svar_kode <= 2] <- "Negativ"   # Dårlige / Meget dårlige
table(d$gruppe)

# Genbrugelig funktion: navn = starten af kolonnenavnet (uden årstal)
di_figur <- function(navn, ylab, titel, log_skala = FALSE) {
  aar <- 2016:2020
  grupper <- c("Positiv", "Neutral", "Negativ")
  gns <- matrix(NA, nrow = 3, ncol = length(aar), dimnames = list(grupper, aar))
  
  for (i in seq_along(aar)) {
    x <- kol(paste(navn, aar[i]))          # fx "Soliditetsgrad 2018"
    if (log_skala) x <- log(x)
    gns[, i] <- tapply(x, d$gruppe, mean, na.rm = TRUE)[grupper]
  }
  
  par(mar = c(5, 4, 4, 1))
  barplot(gns, beside = TRUE, col = c("#2166ac", "#bdbdbd", "#b2182b"),
          ylim = c(0, max(gns) * 1.2), ylab = ylab, main = titel, cex.main = 0.95)
  legend("top", legend = c("Positiv (gode/meget gode)", "Neutral",
                           "Negativ (dårlige/meget dårlige)"),
         fill = c("#2166ac", "#bdbdbd", "#b2182b"), horiz = TRUE, bty = "n", cex = 0.75)
  round(gns, 2)   # tabellen returneres, så tallene kan aflæses
}

# Soliditetsgrad - præcis DI's figur på side 6
di_figur("Soliditetsgrad", "Gns. soliditetsgrad (%)",
         "Soliditetsgrad fordelt på vurdering af lånemuligheder")

# Til sammenligning: log(balance) - DI's figur på side 4
di_figur("Balance", "Gns. log(balance)",
         "Størrelse (log balance) fordelt på vurdering af lånemuligheder",
         log_skala = TRUE)

# (Valgfrit) Afkastningsgrad - DI's figur på side 5
# di_figur("Afkastningsgrad", "Gns. afkastningsgrad (%)",
#          "Afkastningsgrad fordelt på vurdering af lånemuligheder")
