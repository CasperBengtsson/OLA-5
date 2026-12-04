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
# (så vi slipper for at skrive æ/ø/å i kolonnenavnene).
# 'aar' er valgfri: kol("Kortfristet", "2020") finder den kolonne, der
# indeholder BÅDE "Kortfristet" og "2020".
kol <- function(tekst, aar = "") {
  hit <- grepl(tekst, names(d), fixed = TRUE) & grepl(aar, names(d), fixed = TRUE)
  d[[which(hit)[1]]]
}

# Hjælpefunktion til kildeangivelse nederst til højre på alle figurer.
# Den skrives i den ydre margin (outer = TRUE), som vi reserverer med oma.
# adj = 1 betyder højrestillet.
par(oma = c(1.5, 0, 0, 0))   # 1,5 linjes ydre margin i bunden
kilde <- function(tekst) {
  mtext(tekst, side = 1, line = 0.3, outer = TRUE, adj = 1, cex = 0.7, font = 3)
}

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
              main = "72% procent af virksomheder har positive udsyn til lånemuligheder",
              cex.main = 0.95)
text(bp, andel, labels = paste0(round(andel), "%\n(n=", antal, ")"),
     pos = 3, cex = 0.8)
mtext(paste0("N = ", sum(antal), " virksomheder (", sum(is.na(d$svar)),
             " 'Ved ikke' udeladt)"), side = 1, line = 3, cex = 0.8)
kilde("Kilde: Data hentet fra uddelt regnskab, behandlet af os")

# =============================================================
# OPGAVE 3.2 - Cumulative Link Model
# =============================================================
# Forklarende variable - inspireret af DI's "Historisk nemt at låne penge"
# (2019), tabel 2: DI finder at balance (aktiver i alt, logaritme),
# afkastningsgrad og soliditetsgrad er signifikante, mens antal ansatte
# og geografisk placering ikke er. Geografi findes ikke i vores data
# (anonymiseret), og vi har kun ét år, så der er ingen årsdummies.
# Alder bruges i stedet for DI's årstal. Vores egne ekstra variable
# (kort gæld, likviditet, egenkapitalens forrentning og branche)
# tilføjes i en udvidet model bagefter.

d$balance    <- kol("Balance 2020")              # samlede aktiver, 1.000 kr
d$soliditet  <- kol("Soliditetsgrad 2020")       # egenkapital / aktiver, %
d$afkast     <- kol("Afkastningsgrad 2020")      # overskud / aktiver, %
d$ansatte    <- kol("Antal ansatte Cvr-nr.")

# Nye variable:
# Kortfristet gæld som ANDEL af balancen (%). Gæld i kroner ville mest
# måle størrelse igen (store virksomheder har mere af alt), så vi måler
# i stedet hvor stor en del af aktiverne der er finansieret med kort gæld.
d$kort_gaeld_andel <- 100 * kol("Kortfristet", "2020") / d$balance

# Likviditetsgrad = omsætningsaktiver / kortfristet gæld (%). Meget skæv
# (nogle har over 2000%), så vi bruger log().
d$log_likviditet <- log(kol("Likviditetsgrad 2020"))

# Egenkapitalens forrentning = resultat / egenkapital (%)
d$ek_forrentning <- kol("Egenkapital forrentning 2020")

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
                    "log_ansatte", "alder", "branche",
                    "kort_gaeld_andel", "log_likviditet", "ek_forrentning")])
nrow(md)   # ca. 4371 (ca. 50 mangler egenkapitalens forrentning)

# Modelstrategi (som i DI's bilag): fra generel til specifik model.
#   1) Fuld model      = DI's variable fra tabel 1 (dem vi har data for)
#   2) Reduceret model = kun de variable der er signifikante i VORES data
#   3) Udvidet model   = reduceret model + VORES egne variable
#   4) Endelig model   = reduceret model + de af vores variable der bidrager
#
# DI's tabel 1 har 6 variable: balance, afkastningsgrad, soliditetsgrad,
# antal ansatte, geografisk placering og årstal.
#   - Geografisk placering: findes ikke i vores (anonymiserede) data -> udelades
#   - Årstal: vi har kun ét år (2020) -> erstattes af virksomhedens ALDER
# Alle modeller bruger datasættet 'md', så de er estimeret på præcis de
# samme virksomheder. Det er et krav for at kunne sammenligne dem med anova().

# --- 1) Fuld model (DI's variable, alder i stedet for årstal) ---
m_fuld <- clm(svar ~ log_balance + afkast + soliditet + log_ansatte + alder,
              data = md, link = "logit")
summary(m_fuld)

# Hvilke variable bidrager? Likelihood-ratio-test for at fjerne hver variabel
# (lille p-værdi = variablen skal blive i modellen)
drop1(m_fuld, test = "Chisq")

# --- 2) Reduceret model: kun det signifikante fra drop1() --------
# Forventet: log_balance og log_ansatte (afkast, soliditet og alder har p > 0,4)
m_red <- clm(svar ~ log_balance + log_ansatte, data = md, link = "logit")
summary(m_red)

# Var det i orden at fjerne afkast, soliditet og alder?
# (stor p-værdi = ja, den reducerede model er lige så god)
anova(m_red, m_fuld)

# --- 3) Udvidet model: reduceret model + vores egne variable ------
m_udv <- update(m_red, . ~ . + kort_gaeld_andel + log_likviditet +
                  ek_forrentning + branche)
summary(m_udv)

# Hvilke af vores variable bidrager, når de andre er med?
drop1(m_udv, test = "Chisq")

# Bidrager vores fire variable SAMLET set? (lille p-værdi = ja)
anova(m_red, m_udv)

# --- 4) Endelig model: behold kun de af vores variable der bidrager --
# Forventet: kort_gaeld_andel og log_likviditet (ek_forrentning og branche
# har p > 0,5 i drop1(m_udv))
m_slut <- clm(svar ~ log_balance + log_ansatte + kort_gaeld_andel + log_likviditet,
              data = md, link = "logit")
summary(m_slut)
anova(m_red, m_slut)    # er den bedre end den reducerede model?
anova(m_slut, m_udv)    # er den lige så god som den udvidede? (stor p = ja)

# Sammenligning af alle fire modeller (lavest AIC = bedst)
AIC(m_fuld, m_red, m_udv, m_slut)

# Antagelsen om proportional odds (samme hældning ved alle tærskler).
# Stor p-værdi = ingen tegn på brud på antagelsen.
nominal_test(m_red)
nominal_test(m_slut)

# Odds ratios med 95%-konfidensintervaller
exp(cbind(OR = m_red$beta,  confint(m_red)))
exp(cbind(OR = m_slut$beta, confint(m_slut)))

# Fortolkning med forudsagte sandsynligheder:
# En "typisk" virksomhed (median på alle variable) med lille, mellem og
# stor balance. ALLE variable er med i 'ny', så koden virker uanset hvilke
# variable der er i modellen (det var dét der gav fejl før: alder manglede).
ny <- data.frame(log_balance      = log(c(3000, 12000, 50000)),
                 log_ansatte      = median(md$log_ansatte),
                 alder            = median(md$alder),
                 soliditet        = median(md$soliditet),
                 afkast           = median(md$afkast),
                 kort_gaeld_andel = median(md$kort_gaeld_andel),
                 log_likviditet   = median(md$log_likviditet),
                 ek_forrentning   = median(md$ek_forrentning),
                 branche          = factor("Industri", levels = levels(md$branche)))
forudsagt <- predict(m_slut, newdata = ny, type = "prob")$fit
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
              main = "Opfattede lånemuligheder er proportionalt til virksomhedens balance (balance 2020)",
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
kilde("Kilde: Data hentet fra uddelt regnskab, behandlet af os")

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
di_figur <- function(navn, ylab, titel, log_skala = FALSE,
                     kildetekst = "Kilde: Data hentet fra uddelt regnskab, behandlet af os") {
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
  kilde(kildetekst)
  round(gns, 2)   # tabellen returneres, så tallene kan aflæses
}

# Soliditetsgrad - præcis DI's figur på side 6
di_figur("Soliditetsgrad", "Gns. soliditetsgrad (%)",
         "Soliditetsgrad fordelt på vurdering af lånemuligheder")

# Til sammenligning: log(balance) - DI's figur på side 4
di_figur("Balance", "Gns. log(balance)",
         "Størrelse (log balance) fordelt på vurdering af lånemuligheder",
         log_skala = TRUE)

