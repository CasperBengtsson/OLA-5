library(dplyr)
library(lubridate)
library(ggplot2)
library(DBI)
library(RMariaDB)

# ==============================================================================
# Den genandendelige algoritme funktion
# ==============================================================================
tael_personer <- function(df, margin_cm = 30) {
  
  # Fjerner ugyldige eller manglende målinger
  df <- df |> filter(!is.na(distance_cm), distance_cm > 0)
  
  # Beregner dynamisk bagvægelse (85%-percentil) og tærskel/bagvæg
  bagvaeg  <- quantile(df$distance_cm, probs = 0.85, na.rm = TRUE)
  taerskel <- bagvaeg - margin_cm
  
  # Klassificér hver måling som blokeret (TRUE) eller fri (FALSE)
  df <- df |>
    mutate(
      blokeret   = distance_cm < taerskel,
      ny_passage = blokeret & !lag(blokeret, default = FALSE),
      passage_nr = cumsum(ny_passage)
    )
  
  list(
    antal_personer = sum(df$ny_passage),
    bagvaeg_cm     = round(as.numeric(bagvaeg), 1),
    taerskel_cm    = round(as.numeric(taerskel), 1),
    data           = df
  )
}

# ========================================================================================
# Hjælpefunktion der hjælper med at lave alle 4 grafer udfra vores data fra vores datasæt
# ========================================================================================
lav_grafer <- function(res, navn = "Test", farve = "steelblue", skala = 20) {
  
  # GRAF 1: Rå afstandskurve med tærskel og røde prikker
  p1 <- ggplot(res$data, aes(x = tidspunkt, y = distance_cm)) +
    geom_line(color = farve, linewidth = 0.6) +
    geom_hline(yintercept = res$taerskel_cm, linetype = "dashed", color = "red") +
    geom_point(
      data = res$data |> filter(ny_passage),
      color = "red", size = 1.8
    ) +
    labs(
      title    = paste0(navn, " – Rå afstandsmålinger (", res$antal_personer, " passager)"),
      subtitle = paste0("Grænseværdi: ", res$taerskel_cm, " cm | Bagvæg: ", res$bagvaeg_cm, " cm | Rød prik = ny passage"),
      x        = "Tidspunkt",
      y        = "Afstand (cm)"
    ) +
    theme_minimal()
  
  # Beregner antal personer pr. minut
  pr_minut <- res$data |>
    mutate(tidsinterval = floor_date(tidspunkt, unit = "1 minute")) |>
    group_by(tidsinterval) |>
    summarise(antal_personer = sum(ny_passage), .groups = "drop")
  
  # GRAF 2: Søjlediagram pr. minut
  p2 <- ggplot(pr_minut, aes(x = tidsinterval, y = antal_personer)) +
    geom_col(fill = farve, width = 45) +
    geom_text(aes(label = antal_personer), vjust = -0.3, size = 3.2, fontface = "bold") +
    scale_x_datetime(date_labels = "%H:%M") +
    ylim(0, max(pr_minut$antal_personer, 1) + 3) +
    labs(
      title = paste0(navn, " – Antal registrerede passager pr. minut (I alt ", res$antal_personer, ")"),
      x     = "Tidspunkt (pr. minut)",
      y     = "Antal personer"
    ) +
    theme_minimal()
  
  # GRAF 3: Kombineret graf (Dual-akse: Søjler + afstandskurve)
  soejler_mid <- pr_minut |> mutate(tidsinterval = tidsinterval + seconds(30))
  
  p3 <- ggplot() +
    geom_col(
      data = soejler_mid,
      aes(x = tidsinterval, y = antal_personer * skala),
      fill = "lightblue", alpha = 0.6, width = 50
    ) +
    geom_text(
      data = soejler_mid,
      aes(x = tidsinterval, y = antal_personer * skala, label = paste0(antal_personer, " pers.")),
      vjust = -0.3, size = 2.8, color = "darkblue", fontface = "bold"
    ) +
    geom_line(data = res$data, aes(x = tidspunkt, y = distance_cm), color = farve, linewidth = 0.5) +
    geom_hline(yintercept = res$taerskel_cm, linetype = "dashed", color = "red") +
    geom_point(
      data = res$data |> filter(ny_passage),
      aes(x = tidspunkt, y = distance_cm),
      color = "red", size = 1.5
    ) +
    scale_x_datetime(date_labels = "%H:%M") +
    scale_y_continuous(
      name     = "Afstand (cm)",
      sec.axis = sec_axis(~ . / skala, name = "Antal personer pr. minut (søjler)")
    ) +
    labs(
      title    = paste0(navn, " – Kombineret visning: Afstand og personer pr. minut"),
      subtitle = "Lyseblå søjler = personer/min | Linje = afstand | Rød prik = registreret passage",
      x        = "Tidspunkt"
    ) +
    theme_minimal()
  
  # GRAF 4: Lollipop-graf (samme stil som opgavebeskrivelsen)
  start_tid <- min(res$data$tidspunkt)
  
  personer_df <- res$data |>
    mutate(tid_sek = as.numeric(difftime(tidspunkt, start_tid, units = "secs"))) |>
    filter(blokeret, passage_nr > 0) |>
    group_by(passage_nr) |>
    summarise(
      tid_sek     = mean(tid_sek),
      gns_afstand = mean(distance_cm),
      .groups     = "drop"
    )
  
  p4 <- ggplot(personer_df, aes(x = tid_sek, y = gns_afstand)) +
    geom_hline(yintercept = res$taerskel_cm, linetype = "dashed", color = "grey50") +
    geom_segment(
      aes(x = tid_sek, xend = tid_sek, y = res$taerskel_cm, yend = gns_afstand),
      color = "#A93226", linewidth = 1.0
    ) +
    geom_point(color = "#A93226", size = 2.2) +
    scale_y_reverse(limits = c(res$bagvaeg_cm + 10, 0)) +
    labs(
      title    = paste0("Sensorregistreringer over tid – ", navn),
      subtitle = paste0(
        "Grænseværdi ved ", res$taerskel_cm, " cm · ",
        res$antal_personer, " registrerede personer (blocked \u2192 clear)"
      ),
      x        = "Tid (sekunder)",
      y        = "Gennemsnitlig afstand (cm)",
      caption  = "Kilde: Egen data indsamlet med HC-SR04 via AWS Plumber API og MySQL"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title         = element_text(face = "bold"),
      plot.subtitle      = element_text(color = "grey40"),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank()
    )
  
  list(raa = p1, soejler = p2, kombineret = p3, lollipop = p4, tabel_minut = pr_minut)
}

# ==============================================================================
# Henter data fra vores AWS database fra DBeaver
# ==============================================================================
con <- dbConnect(
  RMariaDB::MariaDB(),
  host     = "51.21.104.210",
  user     = "remote",
  password = "Root4983",
  dbname   = "iot"
)

# Data til den kontrollerede test (13:24:00.431 til 13:25:27.948)
db_kontrol <- dbGetQuery(con, "
  SELECT id, timestamp, location, distance_cm, measured_at
  FROM measurements
  WHERE timestamp BETWEEN '2026-12-01 13:24:00.431' AND '2026-12-01 13:25:27.948'
  ORDER BY measured_at ASC
") |>
  mutate(tidspunkt = as.POSIXct(timestamp))

# Data til stresstest (alt det øvrige data fra tidligere på dagen, uden browsertetst id = 1)
db_stresstest <- dbGetQuery(con, "
  SELECT id, timestamp, location, distance_cm, measured_at
  FROM measurements
  WHERE id > 1
    AND timestamp < '2026-12-01 13:22:27.863'
  ORDER BY measured_at ASC
") |>
  mutate(tidspunkt = as.POSIXct(timestamp))

dbDisconnect(con)

# ==============================================================================
# Kører algoritmen & sammenligner i en oversigtstabel
# ==============================================================================
res_kontrol <- tael_personer(db_kontrol, margin_cm = 30)
res_stress  <- tael_personer(db_stresstest, margin_cm = 30)

oversigt <- data.frame(
  Test           = c("Kontrolleret test (13:24:00.431)", "Stresstest (tidligere på dagen)"),
  Maalinger      = c(nrow(res_kontrol$data), nrow(res_stress$data)),
  Bagvaeg_cm     = c(res_kontrol$bagvaeg_cm, res_stress$bagvaeg_cm),
  Taerskel_cm    = c(res_kontrol$taerskel_cm, res_stress$taerskel_cm),
  Talt_algoritme = c(res_kontrol$antal_personer, res_stress$antal_personer)
)

print(oversigt)

# ==============================================================================
# Viser den kontrolleret test i forskllige grafer
# ==============================================================================
grafer_kontrol <- lav_grafer(res_kontrol, navn = "Kontrolleret test", farve = "steelblue")

grafer_kontrol$raa
grafer_kontrol$soejler
grafer_kontrol$kombineret
grafer_kontrol$lollipop
print(grafer_kontrol$tabel_minut)

# ==============================================================================
# Viser stresstest i forskllige grafer
# ==============================================================================
grafer_stress <- lav_grafer(res_stress, navn = "Stresstest (AWS MySQL)", farve = "darkgreen")

grafer_stress$raa
grafer_stress$soejler
grafer_stress$kombineret
grafer_stress$lollipop
print(grafer_stress$tabel_minut)

# ==============================================================================
# Slå op i et bestemt tidspunkt i datasætet
# ==============================================================================
start_opslag <- ymd_hms("2026-12-01 12:00:00")
slut_opslag  <- ymd_hms("2026-12-01 12:15:00")

antal_i_tidsrum <- res_stress$data |>
  filter(tidspunkt >= start_opslag, tidspunkt <= slut_opslag) |>
  summarise(antal_personer = sum(ny_passage))

print(antal_i_tidsrum)
