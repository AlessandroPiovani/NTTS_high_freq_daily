################################################################################
#                                                                              #
#   FATTURAZIONE ELETTRONICA - AMB SEQUENZIALE A TRE PASSI (7, 30.44, 365.24)  #
#   L'effetto di fine mese come stagionalità intra-mensile                     #
#                                                                              #
################################################################################
# Procedura:
#   1. calendario: 12 festività azzerate nel weekend come nel modello finale
#      (interruttore zero_weekend_holidays) + EoM, EoM-1, EoM-2,
#      coefficienti variabili nel tempo (rjd3sts);
#   2. pre-trattamento (outlier) sulla serie corretta per il calendario;
#   3. AMB sequenziale: settimana (7) -> mese (30.436875, con l'effetto di fine
#      mese RIMESSO nella serie, così lo cattura la stagionalità mensile)
#      -> anno (365.2425); LS rimessi nella destagionalizzata;
#   4. DMR (in fondo): tabelle e figure 23-24, confronto con il modello finale
#      se il suo workspace è nella cartella di lavoro.
#
# TUTTI i risultati vanno nella cartella out_dir: grafici (PNG), Excel e
# workspace. Niente viene scritto nella cartella di lavoro principale, quindi
# non si sovrascrivono i risultati del modello finale.
#
# Modifiche rispetto alla versione precedente:
#   - cartella dei risultati separata (out_dir) e salvataggio dei grafici;
#   - colonna SA: in log il calendario va MOLTIPLICATO (prima veniva sommato);
#   - colonna SA: si rimettono solo le festività, perché il fine mese ora sta
#     nella stagionalità mensile (prima si rimetteva tutto Time_Varying, fine
#     mese compreso, cioè il fine mese veniva contato due volte);
#   - la stima congiunta con il calendario fisso (solo per confronto) si chiama
#     pre_pro_joint e non viene più sovrascritta da pre_pro;
#   - periodo mensile 30.436875 come nelle linee del periodogramma;
#   - tolti un mtext() senza grafico e un argomento vuoto (initialParameters = ).
################################################################################

library(rjd3filters)   # per primo: la sua filter() coprirebbe dplyr::filter
library(rjd3toolkit)
library(rjd3highfreq)
library(tidyverse)
library(tidyr)
library(dplyr)
library(ggplot2)
library(lubridate)
library(tseries)
library(lmtest)
library(urca)
library(aTSA)
library(rJava)
library(readxl)
library(openxlsx)
library(rjd3sts)
library(rjd3x11plus)
library(rjd3stl)

# Input definitions

# base_path                 <- "C:\\Users\\alessandro.piovani\\Desktop\\NTTS_high_freq_daily"
base_path                 <- "C:\\Users\\UTENTE\\OneDrive - ISTAT\\Desktop\\NTTS_high_freq_daily"
input_data_path           <- paste0(base_path,"\\Fatturazione_elettronica_e_fatturato_industria\\output_serie_storica_SUM.csv")
monthly_SA_benchmark_path <- paste0(base_path,"\\Fatturazione_elettronica_e_fatturato_industria\\sa_new_fatturato_industria.csv")
setwd(base_path)

# ------------------------------------------------------------------------------
# Cartella dei risultati di questa versione
# ------------------------------------------------------------------------------
# Cartella diversa a seconda del trattamento delle festività nel weekend
# (zero_weekend_holidays), così i risultati delle due versioni non
# si sovrascrivono: results_einvoicing_s30 (festività azzerate nel weekend)
# e results_einvoicing_s30_basic_holidays (festività attive anche nel weekend).
zero_weekend_holidays <- TRUE
out_dir <- if (zero_weekend_holidays) "results_einvoicing_s30" else "results_einvoicing_s30_basic_holidays"
dir.create(out_dir, showWarnings = FALSE)

# Salva il grafico corrente: se p è un ggplot (o un oggetto grid) usa ggsave,
# altrimenti copia la finestra grafica base. Va chiamata subito dopo il grafico.
save_fig <- function(name, p = NULL, w = 24, h = 13) {
  f <- file.path(out_dir, paste0(name, ".png"))
  if (inherits(p, c("ggplot", "gtable", "grob"))) {
    ggsave(f, p, width = w, height = h, units = "cm", dpi = 200, bg = "white")
  } else {
    dev.copy(png, f, width = w, height = h, units = "cm", res = 200)
    dev.off()
  }
  cat("Saved:", f, "\n")
}

blank_par <- par(no.readonly = TRUE) # for plots

# source
source("utilities.R")
source("revision.R")
source("stability.R")

label          <- "Electronic invoicing (taxable amount, €)"
label_original <- "Electronic invoicing (taxable amount, €)"
lab <- label
date_start <- "2019-01-01"
date_end   <- "2025-12-31"

col_to_analyze <- "imposta" # Cambiarlo per analizzare certi settori specifici es. "sett00num_fatture"

period_month <- 30.436875   # durata media del mese (giorni)


# import data
data_input <- read.csv2(input_data_path)

data <- data.frame(Date  = data_input$data,
                   Value = as.numeric(data_input[[col_to_analyze]]))
data$Date <- as.Date(data$Date)

# restrict time period
data <- data %>%
  dplyr::filter(Date >= as.Date(date_start)) %>%
  dplyr::filter(Date <= as.Date(date_end))

print("Values <= 0, substituted with 1")
print(sum(data$Value <= 0))
data$Value[data$Value <= 0] <- 1

################################################################################
######################## Seasonality inspection ################################
################################################################################
######################## raw series
original_data <- ggplot(data, aes(x = Date, y = Value)) +
  geom_line() +
  labs(x = "Year", y = label_original, title = "Unadjusted data")
original_data
save_fig("01_raw_series", original_data)

######################## boxplots
Sys.setlocale("LC_TIME", "C")

data <- data %>%
  mutate(
    day = factor(weekdays(Date),
                 levels = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"),
                 ordered = TRUE),
    month = factor(month.name[month(Date)], levels = month.name, ordered = TRUE),
    day_of_month = factor(day(Date), levels = 1:31, ordered = TRUE),
    year = factor(year(Date), ordered = TRUE)
  )

theme_clean <- theme(
  panel.background = element_blank(),
  panel.grid.major = element_blank(),
  panel.grid.minor = element_blank(),
  axis.line = element_line(color = "black"),
  plot.background = element_blank(),
  plot.title = element_text(hjust = 0.5)
)

box_plot_dow <- ggplot(data, aes(x = day, y = Value)) +
  geom_boxplot(fill = "grey80", color = "black") +
  labs(x = "Day", y = label_original, title = "Day-of-the-week pattern") + theme_clean
box_plot_dow
save_fig("02_boxplot_day_of_week", box_plot_dow)

box_plot_doy <- ggplot(data, aes(x = month, y = Value)) +
  geom_boxplot(fill = "grey80", color = "black") +
  labs(x = "Month", y = label_original, title = "Day-of-the-year pattern") + theme_clean
box_plot_doy
save_fig("03_boxplot_month", box_plot_doy)

box_plot_dom <- ggplot(data, aes(x = day_of_month, y = Value)) +
  geom_boxplot(fill = "grey80", color = "black") +
  labs(x = "Day of month", y = label_original, title = "Day-of-the-month pattern") + theme_clean
box_plot_dom
save_fig("04_boxplot_day_of_month", box_plot_dom)

data <- data %>% select(-day, -month, -year, -day_of_month)


# ==============================================================================
# SPECTRAL ANALYSIS: PERIODOGRAMS WITH CORE PERIODICITIES & EXPANDED HARMONICS
# ==============================================================================

spec_non_seasonal <- spec.pgram(data$Value, log = FALSE, plot = FALSE)

freq_weekly  <- (1:4) / 7
freq_monthly <- (1:15) / period_month
freq_annual  <- (1:3) / 365.2425

par(blank_par)
plot(spec_non_seasonal$freq, spec_non_seasonal$spec, type = "l",
     col = "blue", lwd = 2,
     xlab = "Frequency", ylab = "Spectral density")
abline(v = freq_annual, col = "gray60", lty = 4)
abline(v = freq_monthly, col = "darkred", lty = 3)
abline(v = freq_weekly, col = "gray20", lty = 2)
title(main = "Raw Series - Periodogram", font.main = 1)
legend("topright",
       legend = c("Weekly (7d harmonics: 1-4)", "Monthly (30.4d harmonics: 1-15)", "Annual (365.2d harmonics: 1-3)"),
       col = c("gray20", "darkred", "gray60"),
       lty = c(2, 3, 4), lwd = 1.5, bg = "white", bty = "o")
save_fig("05_periodogram_raw")

################################################################################
##############################  Log-level test #################################
################################################################################

data <- data %>%
  dplyr::mutate(Value = dplyr::if_else(Value <= 0, 1, Value))

jspec     <- rjd3highfreq::.extended_airline_spec(periodicities = c(7, 365.2425), differencing = -1, ar = FALSE, toint = FALSE)
jregarima <- rjd3highfreq::.extended_airline_regarima(y = data$Value, jspec = jspec)
aiccs     <- rjd3highfreq::.extended_airline_loglevel(jregarima = jregarima, jspec = jspec)

if (aiccs[1] <= aiccs[2]) {
  print("No log transformation applied")
  log <- FALSE
} else {
  print("Log transformation applied")
  log <- TRUE
}
aiccs[1]
aiccs[2]

########################### KDE

ts_raw_data <- with(data[order(data$Date), ],
                    ts(Value,
                       start = c(as.numeric(format(min(Date), "%Y")),
                                 as.numeric(format(min(Date), "%j"))),
                       frequency = 365))

xlim_range <- c(-0.5, 0.5)
ylim_range <- c(0, 7.5)

KDE_raw <- plot_kde_acf(raw_data = ts_raw_data, lags = c(7, 30, 365), window_cycles = c(4, 3, 2),
                        xlim_min = xlim_range[1], xlim_max = xlim_range[2],
                        ylim_min = ylim_range[1], ylim_max = ylim_range[2],
                        show_legend = TRUE, title_label = "KDE of rolling ACF for raw data")
KDE_raw
save_fig("06_kde_raw", KDE_raw)

################################################################################
########################## Pre-processing ######################################
################################################################################
########################## calendar effects
italian_calendar <- rjd3toolkit::national_calendar(days = list(
  rjd3toolkit::fixed_day(4, 25),
  rjd3toolkit::fixed_day(6, 2),
  rjd3toolkit::fixed_day(12, 8),
  rjd3toolkit::fixed_day(12, 26),
  rjd3toolkit::fixed_day(1, 6),
  rjd3toolkit::special_day('NEWYEAR'),
  rjd3toolkit::special_day('EASTERMONDAY'),
  rjd3toolkit::special_day('MAYDAY'),
  rjd3toolkit::special_day('ASSUMPTION'),
  rjd3toolkit::special_day('ALLSAINTSDAY'),
  rjd3toolkit::special_day('CHRISTMAS'),
  rjd3toolkit::special_day('EASTER')
))
# Festività come nel modello finale: si parte da type = "All" e si azzerano le
# 11 festività quando cadono di sabato o domenica; Pasqua (sempre di domenica)
# è ricavata dal Lunedì dell'Angelo. Così le festività sono trattate allo
# stesso modo nelle due versioni, e il confronto riguarda solo gli effetti
# mensili (regressori nel modello finale, stagionalità mensile qui).
# Per tornare al calendario base (festività attive anche nel weekend) mettere
# zero_weekend_holidays <- FALSE all'inizio dello script (vicino a out_dir).

cal_all <- rjd3toolkit::holidays(
  calendar = italian_calendar,
  start = min(data$Date), length = nrow(data),
  type = "All", nonworking = c(6, 7))

cal_reg <- cal_all
if (zero_weekend_holidays) {
  wd_h <- lubridate::wday(data$Date, week_start = 1)            # 1 = lunedì ... 7 = domenica
  cal_reg[, 1:11] <- cal_all[, 1:11] * (wd_h <= 5)              # festività solo nei giorni feriali
  easter_monday   <- as.numeric(cal_all[, 7])                    # 7a colonna = Easter Monday
  cal_reg[, 12]   <- c(easter_monday[-1], 0)                     # 12a colonna = Pasqua (giorno prima)
  stopifnot(
    sum(easter_monday) > 0,
    all(wd_h[easter_monday == 1] == 1),                          # Pasquetta sempre di lunedì
    all(wd_h[cal_reg[, 12] == 1] == 7),                          # Pasqua sempre di domenica
    sum(cal_reg[, 12]) == sum(easter_monday),
    all(wd_h[rowSums(cal_reg[, 1:11, drop = FALSE]) > 0] <= 5)   # nessuna festività nel weekend
  )
}

colnames(cal_reg) <- c("Liberation Day", "Republic Day", "Immaculate Conception", "St. Stephen's Day", "Epiphany",
                       "New Year's Day", "Easter Monday", "Labour Day", "Assumption of Mary", "All Saints' Day", "Christmas", "Easter")

####### End of Month Effect
eom_regressors <- generate_eom_regressors(data$Date, num_days_before = 2)
cal_reg <- cbind(cal_reg, eom_regressors)

######################## stima congiunta, coefficienti fissi (solo per confronto)
# Prima si chiamava pre_pro e veniva sovrascritta più sotto: ora ha un nome suo.
pre_pro_joint <- fractionalAirlineEstimation(
  y = data$Value,
  x = cal_reg,
  log = log,
  criticalValue = 6,
  periods = c(7, 365.2425),
  outliers = c("ao", "wo", "ls"), y_time = data$Date)

print(pre_pro_joint)
par(blank_par)
plot(pre_pro_joint)
save_fig("07_preprocessing_joint_fixed_calendar")


######################## pre-processing with time varying calendar effect

sm2 <- model()
eq2 <- equation("eq")
add(sm2, sarima("airline", c(7), c(0, 1, 1), c(0, 1, 1)))
add(sm2, reg("cal", cal_reg, 0.1))

y_sts <- if (log) log(data$Value) else data$Value
rslt2 <- rjd3sts::estimate(sm2, y_sts,
                           marginal = F,
                           initialization = "SqrtDiffuse",
                           optimizer = "LevenbergMarquardt",
                           concentrated = T,
                           precision = 1e-10)

fs  <- result(rslt2, "ssf.filtered.states")
ss  <- result(rslt2, "ssf.smoothing.states")
cmp <- result(rslt2, "ssf.smoothing.components")

colors <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#FFFF33",
            "#A65628", "#F781BF", "#999999", "#66C2A5", "#FC8D62", "#8DA0CB",
            "#053061", "#2166AC", "#4393C3")

y_range <- range(ss[, 10:24], na.rm = TRUE)
options(scipen = 999)
par(blank_par)
layout(matrix(c(1, 2), nrow = 2), heights = c(4, 1))
plot(data$Date, ss[, 10], type = "l", col = colors[1],
     xlab = "Time", ylab = if (log) "Calendar effect (log-scale)" else "Calendar effect",
     ylim = y_range, main = "")
for (i in 11:24) lines(data$Date, ss[, i], col = colors[i - 9])
mtext(paste0(label_original, ": ", "Calendar effects variation over time"),
      side = 3, line = 1, font = 1, cex = 1.2, family = "sans")
par(mar = c(0, 0, 0, 2))
plot.new()
legend("center",
       legend = c("Liberation Day", "Republic Day", "Immaculate Conception", "St. Stephen's Day", "Epiphany",
                  "New Year's Day", "Easter Monday", "Labour Day", "Assumption of Mary", "All Saints' Day", "Christmas", "Easter", "EoM", "EoM-1", "EoM-2"),
       col = colors, lty = 1, ncol = 3, cex = 0.9, bty = "n")
save_fig("08_calendar_effects_time_varying", h = 16)
layout(matrix(1))
par(blank_par)

if (log) {
  data$Value_td_adjusted <- exp(log(data$Value) - cmp[, 2])
  data$Time_Varying      <- exp(cmp[, 2])
} else {
  data$Value_td_adjusted <- data$Value - cmp[, 2]
  data$Time_Varying      <- cmp[, 2]
}


######################## estrazione separata: holiday puri vs EoM
# ss (ssf.smoothing.states) ha, nelle colonne 10:24, gli stati (coefficienti
# time-varying) dei 15 regressori di cal_reg, nello stesso ordine con cui sono
# stati passati a reg("cal", cal_reg, 0.1):
#   10:21 -> le 12 holiday (Liberation Day ... Easter)
#   22:24 -> EoM, EoM-1, EoM-2
# ATTENZIONE: allineamento implicito. Se cambi il modello sm2 (es. aggiungi
# un'altra componente di stato prima di "cal"), questi indici vanno rivisti.

n_holiday_cols <- 12
n_eom_cols     <- 3

holiday_state_idx <- 10:(10 + n_holiday_cols - 1)                                 # 10:21
eom_state_idx     <- (10 + n_holiday_cols):(10 + n_holiday_cols + n_eom_cols - 1)  # 22:24

cal_reg_holidays <- as.matrix(cal_reg[, 1:n_holiday_cols])
cal_reg_eom      <- as.matrix(cal_reg[, (n_holiday_cols + 1):(n_holiday_cols + n_eom_cols)])

# Contributo di ogni regressore: coefficiente(t) * indicatore(t), sommato sui regressori
cal_effect_holidays <- rowSums(ss[, holiday_state_idx] * cal_reg_holidays)
cal_effect_eom      <- rowSums(ss[, eom_state_idx]     * cal_reg_eom)

# Controllo di coerenza: la somma delle due parti deve ricostruire cmp[,2]
check_diff <- max(abs((cal_effect_holidays + cal_effect_eom) - cmp[, 2]), na.rm = TRUE)
print(paste("Max scostamento ricostruzione cal. effect:", check_diff))
# Se check_diff non è vicino a zero, l'allineamento colonne sopra è sbagliato.

# Versioni nella scala del modello (log se log == TRUE)
data$Calendar_effect_holidays_raw <- cal_effect_holidays
data$Calendar_effect_eom_raw      <- cal_effect_eom

# Versioni in scala di livello, coerenti con Time_Varying
if (log) {
  data$Calendar_effect_holidays <- exp(cal_effect_holidays)
  data$Calendar_effect_eom      <- exp(cal_effect_eom)
} else {
  data$Calendar_effect_holidays <- cal_effect_holidays
  data$Calendar_effect_eom      <- cal_effect_eom
}


#################### pre-processing (solo outlier, sulla serie corretta per il calendario)

pre_pro <- fractionalAirlineEstimation(
  y = data$Value_td_adjusted,
  log = log,
  criticalValue = 6,
  periods = c(7, 365.2425),
  outliers = c("ao", "wo", "ls"), y_time = data$Date)

print(pre_pro)
par(blank_par)
plot(pre_pro, main = label_original)
save_fig("09_preprocessing_outliers")

ls_presents <- (!is.null(pre_pro$model$component_ls) &&
                  length(pre_pro$model$component_ls) > 0 &&
                  !(length(pre_pro$model$component_ls) == 1 && is.na(pre_pro$model$component_ls)))

################################################################################
########################## AMB #################################################
################################################################################
######################## sequential approach: 7 -> 30.44 -> 365.24

lin_series <- pre_pro$model$linearized

amb.dow <- rjd3highfreq::fractionalAirlineDecomposition(
  y = lin_series,
  period = 7,
  y_time = data$Date)

if (log && !grepl("\\(log-scale\\)", label)) label <- paste0(label_original, " (log-scale)")

options(scipen = 999)
print(amb.dow)
par(blank_par)
plot(amb.dow, main = "sequential approach, s=7")
mtext(label, side = 2, line = 2.5)
save_fig("10_amb_dow", h = 16)


######################## riaggiunta EoM + destagionalizzazione mensile

# amb.dow$decomposition$sa è nella stessa scala di lin_series (log se
# log == TRUE): si rimette la versione _raw dell'effetto di fine mese, nella
# stessa scala, così la stagionalità mensile lo cattura.
dow_sa_with_eom <- amb.dow$decomposition$sa + data$Calendar_effect_eom_raw

amb.dom <- rjd3highfreq::fractionalAirlineDecomposition(
  y = dow_sa_with_eom,
  period = period_month,
  y_time = data$Date)

par(blank_par)
options(scipen = 999)
plot(amb.dom, main = paste0("sequential approach, s=", period_month))
mtext(label, side = 2, line = 2.5)
save_fig("11_amb_dom", h = 16)
print(amb.dom)


######################## step DOY: parte dal residuo DOM-adjusted

amb.doy <- rjd3highfreq::fractionalAirlineDecomposition(
  y = amb.dom$decomposition$sa,
  period = 365.2425,
  y_time = data$Date)

if (ls_presents) {
  if (log) {
    # component_ls è un rapporto in scala di livello (neutro = 1): in log si somma il suo log
    amb.doy$decomposition$sa <- amb.doy$decomposition$sa + log(pre_pro$model$component_ls)
  } else {
    amb.doy$decomposition$sa <- amb.doy$decomposition$sa + pre_pro$model$component_ls
  }
}

par(blank_par)
options(scipen = 999)
plot(amb.doy, main = "sequential approach, s=365.2425")
mtext(label, side = 2, line = 2.5)
save_fig("12_amb_doy", h = 16)
print(amb.doy)

if (log) amb.doy$decomposition$sa <- exp(amb.doy$decomposition$sa)


par(blank_par)
layout(matrix(1:2, ncol = 2), widths = c(4, 1.5))
par(mar = c(5, 4, 4, 2))
plot(amb.dow$decomposition$y_time, data$Value,
     type = "l", col = "#F1C232", xlab = "Time", ylab = "")
lines(amb.dow$decomposition$y_time, amb.doy$decomposition$sa, col = "#006400")
title(main = "Sequential AMB", font.main = 1)
par(mar = c(0, 0, 0, 0))
plot.new()
legend("center", legend = c("Raw", "SA"), col = c("#F1C232", "#006400"),
       lty = 1, bty = "n", cex = 1.1)
save_fig("13_raw_vs_sa")
par(blank_par)


# dow vs dom vs doy
y_vals <- c(amb.dow$decomposition$s, amb.dom$decomposition$s, amb.doy$decomposition$s)
y_min <- min(y_vals)
y_max <- max(y_vals)
margin <- 0.025 * (y_max - y_min)

par(blank_par)
layout(matrix(1:2, ncol = 2), widths = c(4, 1.5))
par(mar = c(5, 4, 4, 2))
plot(amb.dow$decomposition$y_time, amb.dow$decomposition$s,
     type = "l", col = "#FC8D62", xlab = "Time", ylab = "",
     ylim = c(y_min - margin, y_max + margin))
lines(amb.dom$decomposition$y_time, amb.dom$decomposition$s, col = "#377EB8")
lines(amb.doy$decomposition$y_time, amb.doy$decomposition$s, col = "blue")
title(ylab = label)
title(main = "Sequential AMB", font.main = 1)
par(mar = c(0, 0, 0, 0))
plot.new()
legend("center", legend = c("DOW", "DOM", "DOY"),
       col = c("#FC8D62", "#377EB8", "blue"), lty = 1, bty = "n", cex = 1.1)
save_fig("14_seasonal_components")
par(blank_par)


################################################################################
#################                S-I Ratio                    ##################
################################################################################

out_amb_seq <- compute_si_daily(log = FALSE, s7 = amb.dow$decomposition$s, i = amb.doy$decomposition$i, dates = data$Date)
si_amb_seq  <- plot_si_weekly(dates = out_amb_seq$daily$date, si = out_amb_seq$daily$si,
                              s7 = amb.dow$decomposition$s, log_ratio = FALSE, show = "points")
save_fig("15_si_ratio_weekly", si_amb_seq)


######################### Decomposition diagnostics ############################

seasonality_f(data$Value, period = 7)
seasonality_f(data$Value, period = 365.2425)
seasonality_kruskalwallis(data$Value, period = 7)
seasonality_kruskalwallis(data$Value, period = 365.2425)
seasonality_periodogram(data$Value, period = 365.2425)
seasonality_periodogram(data$Value, period = 7)
seasonality_qs(data$Value, period = 7)
seasonality_qs(data$Value, period = 365.2425)

seasonality_f(amb.doy$decomposition$sa, period = 7)
seasonality_f(amb.doy$decomposition$sa, period = 365.2425)
seasonality_kruskalwallis(amb.doy$decomposition$sa, period = 7)
seasonality_kruskalwallis(amb.doy$decomposition$sa, period = 365.2425)
seasonality_periodogram(amb.doy$decomposition$sa, period = 365.2425)
seasonality_periodogram(amb.doy$decomposition$sa, period = 7)
seasonality_qs(amb.doy$decomposition$sa, period = 7)
seasonality_qs(amb.doy$decomposition$sa, period = 365.2425)


######################## spectral diagnostics (periodogram)

par(blank_par)
layout(matrix(1:2, ncol = 2), widths = c(4, 1.5))
par(mar = c(5, 4, 4, 2))
periodogram_raw_data <- spec.pgram(data$Value, log = FALSE, plot = FALSE)
periodogram_ambSeq   <- spec.pgram(amb.doy$decomposition$sa, log = FALSE, plot = FALSE)
plot(periodogram_raw_data$freq, periodogram_raw_data$spec, type = "l",
     col = "blue", lwd = 2, xlab = "Frequency", ylab = "Spectral density")
lines(periodogram_ambSeq$freq, periodogram_ambSeq$spec, col = "red", lwd = 2)
abline(v = c(1/7, 2/7, 3/7), col = "gray", lty = 2)
abline(v = c(1/365.2425, 2/365.2425, 3/365.2425), col = "gray", lty = 4)
abline(v = freq_monthly, col = "darkred", lty = 3)
title(main = "Sequential AMB", font.main = 1)
par(mar = c(0, 0, 0, 0))
plot.new()
legend("center", legend = c("Raw", "SA"), col = c("blue", "red"),
       lty = 1, lwd = 2, bty = "n", cex = 1.1)
save_fig("16_periodogram_raw_vs_sa")
par(blank_par)


######################## irregular component analysis

results_ambSeq_irr <- analyze_irregular(amb.doy$decomposition$i, name = "AMB Sequential")

plot(results_ambSeq_irr$acf)
save_fig("17_irregular_acf")
plot(results_ambSeq_irr$pacf)
save_fig("18_irregular_pacf")

standardize <- function(x) {
  x <- x[!is.na(x)]
  (x - mean(x)) / sd(x)
}
irr_ambSeq_std <- standardize(amb.doy$decomposition$i)
plot_hist_panel(amb.doy$decomposition$i, irr_ambSeq_std, "AMB seq")
save_fig("19_irregular_histogram")
par(blank_par)


################################################################################
######################### KDE analysis #########################################
################################################################################

ts_sa_AMB_seq <- ts(
  amb.doy$decomposition$sa,
  start = c(as.numeric(format(min(amb.doy$decomposition$y_time), "%Y")),
            as.numeric(format(min(amb.doy$decomposition$y_time), "%j"))),
  frequency = 365)

KDE_AMB_seq_7_365 <- plot_kde_acf(raw_data = ts_raw_data, sa_data = ts_sa_AMB_seq, lags = c(7, 365),
                                  window_cycles = c(4, 2),
                                  xlim_min = xlim_range[1], xlim_max = xlim_range[2],
                                  ylim_min = ylim_range[1], ylim_max = ylim_range[2],
                                  show_legend = TRUE, title_label = "KDE of rolling ACF for AMB sequential")
KDE_AMB_seq_7_365
save_fig("20_kde_sa_lags_7_365", KDE_AMB_seq_7_365)

KDE_AMB_seq_30 <- plot_kde_acf(raw_data = ts_raw_data, sa_data = ts_sa_AMB_seq, lags = c(30),
                               window_cycles = c(3),
                               xlim_min = xlim_range[1], xlim_max = xlim_range[2],
                               ylim_min = ylim_range[1], ylim_max = ylim_range[2],
                               show_legend = TRUE, title_label = "KDE of rolling ACF for AMB sequential")
KDE_AMB_seq_30
save_fig("21_kde_sa_lag_30", KDE_AMB_seq_30)

################################################################################
######################### MONTHLY SA_CA COMPARISON  ############################
################################################################################

year_start   <- "2023-01-01"
year_end     <- "2023-12-31"
sa_end_extra <- "2024-01-31"

Sys.setlocale("LC_TIME", "C")

res     <- aggregate_daily_to_monthly(data, fun = mean)
SA_full <- sa_all_methods(res)
SA      <- SA_full %>% filter_range("date", year_start, sa_end_extra)
data2   <- filter_range(data, "Date", year_start, year_end)

p_cmp <- plot_sa_ca_comparison(
  sa_vector    = amb.doy$decomposition$sa,
  sa_column    = "TRAMO_SEATS",
  title        = "Sequential AMB",
  legend_label = "SA monthly (TRAMO-SEATS)",
  log          = log,
  series       = "SA",
  cal_effect   = data$Calendar_effect_holidays   # solo festività, senza EoM
)
save_fig("22_monthly_comparison", p_cmp)


################################################################################
#                              Produce Outputs                                 #
################################################################################

# Effetto di calendario da rimettere per la colonna SA: SOLO le festività.
# Il fine mese è ora nella stagionalità mensile (amb.dom), quindi rimettere
# tutto Time_Varying lo conterebbe due volte.
cal_holidays <- data$Calendar_effect_holidays
sa_with_cal  <- if (log) amb.doy$decomposition$sa * cal_holidays else amb.doy$decomposition$sa + cal_holidays

sa_outputs <- produce_outputs(
  data = data,
  sa_daily = amb.doy$decomposition$sa,
  calendar_effect = cal_holidays
)

# -----------------------------
# DAILY
# -----------------------------
# SA_CA: destagionalizzata (settimana, mese, anno) e corretta per le festività
# SA:    SA_CA con le festività rimesse (in log moltiplicate, in livelli sommate)
daily <- data.frame(
  Date  = data$Date,
  Raw   = data$Value,
  SA_CA = amb.doy$decomposition$sa,
  SA    = sa_with_cal
)

# -----------------------------
# MONTHLY
# -----------------------------
raw_monthly <- daily %>%
  mutate(month = floor_date(Date, "month")) %>%
  group_by(month) %>% summarise(Raw_monthly = mean(Raw, na.rm = TRUE))

sa_ca_monthly <- daily %>%
  mutate(month = floor_date(Date, "month")) %>%
  group_by(month) %>% summarise(SA_CA_monthly = mean(SA_CA, na.rm = TRUE))

sa_monthly <- daily %>%
  mutate(month = floor_date(Date, "month")) %>%
  group_by(month) %>% summarise(SA_monthly = mean(SA, na.rm = TRUE))

rsa_monthly <- data.frame(
  Date = seq(from = floor_date(min(data$Date), "month"), by = "month",
             length.out = length(SA_full$TRAMO_SEATS)),
  RSAfull_TRAMO_SEATS = as.numeric(SA_full$TRAMO_SEATS)
)

monthly <- raw_monthly %>%
  left_join(sa_monthly, by = "month") %>%
  left_join(sa_ca_monthly, by = "month") %>%
  left_join(rsa_monthly, by = c("month" = "Date")) %>%
  rename(Date = month)


################################################################################
#   DMR: DIAGNOSTICA DEL CALENDARIO, VERSIONE s = 30 VS MODELLO FINALE         #
################################################################################
# DMR_t = SA_CA del giorno / mediana della SA_CA del suo mese (stesso anno).
# Domanda chiave: la stagionalità mensile (s = 30.44) cattura il fine mese
# allo stesso modo nei feriali, il sabato e la domenica? Nel modello finale
# l'effetto di fine mese vale circa x8.6 un feriale normale, x30 un sabato
# normale e x69 una domenica normale: un fattore stagionale dà lo stesso
# effetto relativo in ogni giorno della settimana, quindi ci si aspettano
# errori di segno opposto tra feriali e weekend (tabella 3 e figura 23).
#
# Confronto con il modello finale (32 regressori): si legge daily$SA_CA dal
# workspace di electronic_payments_claude.R, se c'è nella cartella di lavoro.
# Attenzione: anche il vecchio script electronic_payments.R salvava un
# workspace con lo stesso nome. Il controllo sui 32 regressori serve a
# essere sicuri che sia quello del modello finale.
# ------------------------------------------------------------------------------
tol_dmr  <- 0.05
final_ws <- "workspace_electronic_payments_LOG_SUM.RData"

sa_ca_list <- list("s = 30 (monthly seasonal)" = as.numeric(daily$SA_CA))
if (file.exists(final_ws)) {
  env_final <- new.env()
  load(final_ws, envir = env_final)
  ok_final <- exists("daily", envir = env_final, inherits = FALSE) &&
    exists("cal_reg", envir = env_final, inherits = FALSE) &&
    ncol(env_final$cal_reg) == 32 &&
    isTRUE(all(as.Date(env_final$daily$Date) == as.Date(daily$Date)))
  if (ok_final) {
    sa_ca_list[["Final calendar"]] <- as.numeric(env_final$daily$SA_CA)
    cat("Final model read from", final_ws, "\n")
  } else {
    cat("The workspace", final_ws, "is not the final model (32 regressors, same dates): comparison skipped\n")
  }
  rm(env_final)
} else {
  cat("Final workspace not found: DMR only for the s = 30 version\n")
}

# Variabili dei giorni
wd_d     <- wday(daily$Date, week_start = 1)                       # 1 = lunedì ... 7 = domenica
dom_d    <- day(daily$Date)
toeom_d  <- as.integer(days_in_month(daily$Date)) - dom_d          # 0 = ultimo giorno del mese
month_d  <- format(daily$Date, "%Y-%m")                            # mese dello stesso anno
type_d   <- factor(ifelse(wd_d == 7, "Sunday", ifelse(wd_d == 6, "Saturday", "Weekday")),
                   levels = c("Weekday", "Saturday", "Sunday"))
hol_d    <- rowSums(cal_all[, 1:11, drop = FALSE]) > 0             # 11 festività (Pasqua esclusa), in qualsiasi giorno
wd_lab   <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")

# Giorni con un effetto mensile: un'etichetta per giorno (la prima vera vince,
# come nella diagnostica del modello finale)
special_lab_d <- case_when(dom_d == 1  ~ "Day 1",
                           dom_d == 15 ~ "Day 15",
                           dom_d == 20 ~ "Day 20",
                           toeom_d == 0 ~ "EoM",
                           toeom_d %in% 1:5 ~ paste0("EoM-", toeom_d),
                           TRUE ~ NA_character_)
special_levels <- c("EoM", paste0("EoM-", 1:5), "Day 1", "Day 15", "Day 20")

dmr_all <- bind_rows(lapply(names(sa_ca_list), function(v) {
  x <- sa_ca_list[[v]]
  data.frame(version = v, Date = daily$Date, dom = dom_d, to_eom = toeom_d,
             wd = wd_d, day_type = type_d, holiday = hol_d,
             special = special_lab_d,
             DMR = x / ave(x, month_d, FUN = function(z) median(z, na.rm = TRUE)))
})) %>% mutate(version = factor(version, levels = names(sa_ca_list)))

# Mediane per gruppo, una colonna per versione, più il numero di giorni
dmr_table <- function(df, groups) {
  df %>%
    group_by(across(all_of(c(groups, "version")))) %>%
    summarise(median_DMR = round(median(DMR, na.rm = TRUE), 3), n = n(), .groups = "drop") %>%
    pivot_wider(names_from = version, values_from = median_DMR) %>%
    as.data.frame()
}
# Quante celle escono dalla tolleranza, per versione
n_out <- function(tab) sapply(names(sa_ca_list), function(v)
  if (v %in% names(tab)) sum(abs(tab[[v]] - 1) > tol_dmr, na.rm = TRUE) else NA)

# 1) Giorno del mese
dmr_t1 <- dmr_table(dmr_all, "dom")
cat("\n=== DMR 1. Day of the month ===\n"); print(dmr_t1)

# 2) Giorni alla fine del mese (0 = ultimo giorno)
dmr_t2 <- dmr_table(dmr_all %>% dplyr::filter(to_eom <= 9), "to_eom")
cat("\n=== DMR 2. Days to month end ===\n"); print(dmr_t2)

# 3) Giorni con effetto mensile, per tipo di giorno (la tabella chiave)
dmr_t3 <- dmr_table(dmr_all %>% dplyr::filter(!is.na(special)) %>%
                      mutate(special = factor(special, special_levels)),
                    c("special", "day_type"))
cat("\n=== DMR 3. Month days by type of day ===\n"); print(dmr_t3)

# 4) Ultimo giorno lavorativo: EoM-1 ed EoM-2 feriali, venerdì vs lunedì-giovedì
dmr_t4 <- dmr_table(dmr_all %>% dplyr::filter(to_eom %in% 1:2, wd <= 5) %>%
                      mutate(day = ifelse(wd == 5, "Friday", "Monday-Thursday")),
                    c("to_eom", "day"))
cat("\n=== DMR 4. Last working day (EoM-1, EoM-2 on weekdays) ===\n"); print(dmr_t4)

# 5) Festività, per giorno della settimana in cui cadono
dmr_t5 <- dmr_table(dmr_all %>% dplyr::filter(holiday) %>%
                      mutate(weekday = factor(wd, 1:7, wd_lab)), "weekday")
cat("\n=== DMR 5. Holidays by weekday ===\n"); print(dmr_t5)

# Riepilogo: celle fuori da 1 +/- 5%
dmr_summary <- data.frame(
  table = c("1 Day of month", "2 Days to month end", "3 Month days by type of day",
            "4 Last working day", "5 Holidays by weekday"),
  cells = c(nrow(dmr_t1), nrow(dmr_t2), nrow(dmr_t3), nrow(dmr_t4), nrow(dmr_t5)),
  do.call(rbind, lapply(list(dmr_t1, dmr_t2, dmr_t3, dmr_t4, dmr_t5), n_out)),
  check.names = FALSE)
names(dmr_summary)[-(1:2)] <- paste("outside +/-5%:", names(sa_ca_list))
cat("\n=== DMR summary ===\n"); print(dmr_summary)

# Figure (stesso stile delle slide: fascia grigia = tolleranza, linea = 1)
dmr_cols <- c("s = 30 (monthly seasonal)" = "#009E73", "Final calendar" = "#0072B2")
tol_layers <- list(
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 1 - tol_dmr, ymax = 1 + tol_dmr,
           fill = "grey88", alpha = 0.8),
  geom_hline(yintercept = 1, linetype = 2, color = "grey40"))
theme_dmr <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        axis.line = element_line(color = "black"), legend.position = "top",
        legend.title = element_blank(), strip.text = element_text(face = "bold"))

# Limiti dell'asse y dai baffi dei boxplot (i punti estremi restano nel calcolo)
whisker_ylim <- function(df, groups) {
  w <- df %>% group_by(across(all_of(groups))) %>%
    summarise(q1 = quantile(DMR, 0.25, na.rm = TRUE), q3 = quantile(DMR, 0.75, na.rm = TRUE),
              lo = max(min(DMR, na.rm = TRUE), q1 - 1.5 * (q3 - q1)),
              hi = min(max(DMR, na.rm = TRUE), q3 + 1.5 * (q3 - q1)), .groups = "drop")
  yl <- c(min(w$lo, 1 - tol_dmr), max(w$hi, 1 + tol_dmr))
  yl + c(-1, 1) * 0.04 * diff(yl)
}

# 23) Giorni con effetto mensile per tipo di giorno, boxplot affiancati
df23 <- dmr_all %>% dplyr::filter(!is.na(special)) %>% mutate(special = factor(special, special_levels))
p23 <- ggplot(df23, aes(special, DMR, fill = version, color = version)) +
  tol_layers +
  geom_boxplot(width = 0.75, position = position_dodge(0.85), alpha = 0.30,
               linewidth = 0.45, outlier.size = 0.6, outlier.alpha = 0.5) +
  facet_wrap(~ day_type, nrow = 1) +
  scale_fill_manual(values = dmr_cols) + scale_color_manual(values = dmr_cols) +
  coord_cartesian(ylim = whisker_ylim(df23, c("special", "day_type", "version"))) +
  labs(x = NULL, y = "DMR") + theme_dmr +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
p23
save_fig("23_dmr_month_days_by_type_of_day", p23, w = 28, h = 13)

# 24) Mediana del DMR per giorno del mese
p24 <- ggplot(dmr_all %>% group_by(version, dom) %>% summarise(med = median(DMR, na.rm = TRUE), .groups = "drop"),
              aes(factor(dom), med, color = version, group = version)) +
  tol_layers +
  geom_line(linewidth = 0.6, alpha = 0.6) + geom_point(size = 2.2) +
  scale_color_manual(values = dmr_cols) +
  scale_x_discrete(breaks = as.character(c(1, 5, 10, 15, 20, 25, 31))) +
  labs(x = "Day of the month", y = "Median DMR") + theme_dmr
p24
save_fig("24_dmr_median_day_of_month", p24)


# -----------------------------
# EXPORT EXCEL (nella cartella dei risultati)
# -----------------------------
log_suffix <- if (log) "LOG" else "LEVEL"

write.xlsx(
  list(Daily = daily, Monthly = monthly,
       DMR_day_of_month = dmr_t1, DMR_days_to_month_end = dmr_t2,
       DMR_month_days_by_type = dmr_t3, DMR_last_working_day = dmr_t4,
       DMR_holidays_by_weekday = dmr_t5, DMR_summary = dmr_summary),
  file = file.path(out_dir, paste0("seasonal_adjustment_outputs_Payments_", log_suffix, "_s30_SUM.xlsx")),
  overwrite = TRUE
)


################################################################################
#                               Save workspace                                 #
################################################################################

save.image(file = file.path(out_dir, "workspace_electronic_payments_LOG_s30_SUM.RData"))
cat("\nAll results saved in:", normalizePath(out_dir), "\n")