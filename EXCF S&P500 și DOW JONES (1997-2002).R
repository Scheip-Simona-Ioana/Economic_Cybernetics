
# --- PASUL 0: Încarcare pachete ---
library(quantmod)
library(dplyr)

# --- PASUL 1: Setare perioadă ---
start_date <- as.Date("1997-01-01")
end_date   <- as.Date("2002-12-31")

# --- PASUL 2: Descărcare date ---
getSymbols("^GSPC", src = "yahoo", from = start_date, to = end_date)  # S&P 500
getSymbols("^DJI",  src = "yahoo", from = start_date, to = end_date)  # Dow Jones

# --- PASUL 3: Extrage prețul de închidere ---
sp500 <- Cl(GSPC)
dow   <- Cl(DJI)

# --- PASUL 4: Transformare logaritmică ---
lsp500 <- log(sp500)
ldow   <- log(dow)

# --- PASUL 5: Funcție pentru pregătire date EXCF ---
excf_data <- function(P) {
  P_num <- as.numeric(P)
  dP  <- diff(P_num)
  P_1 <- P_num[-length(P_num)]
  df  <- data.frame(dP = dP, P_1 = P_1)
  return(df)
}

excf_sp500 <- excf_data(lsp500)
excf_dow   <- excf_data(ldow)

# --- PASUL 6: Estimarea modelului EXCF ---
model_sp500 <- lm(dP ~ P_1, data = excf_sp500)
model_dow   <- lm(dP ~ P_1, data = excf_dow)

# --- PASUL 7: Calcul linie de bază EXCF ---
P0_sp500 <- coef(model_sp500)[1] + coef(model_sp500)[2] * as.numeric(lsp500[-length(lsp500)])
P0_dow   <- coef(model_dow)[1] + coef(model_dow)[2] * as.numeric(ldow[-length(ldow)])

# --- PASUL 8: Coeficienți EXCF ---
omega_sp500 <- coef(model_sp500)[2] + 1
omega_dow   <- coef(model_dow)[2] + 1

cat("Coeficient EXCF S&P 500: ", round(omega_sp500, 4), "\n")
cat("Coeficient EXCF Dow Jones: ", round(omega_dow, 4), "\n")

# --- PASUL 9: Funcție pentru a marca posibile bule ---
highlight_bubble <- function(price, baseline, threshold = 1.02) {
  bubble <- price > baseline * threshold
  return(bubble)
}

bubble_sp500 <- highlight_bubble(as.numeric(lsp500[-1]), P0_sp500)
bubble_dow   <- highlight_bubble(as.numeric(ldow[-1]), P0_dow)

# --- Funcție pentru gruparea perioadelor consecutive de bulă ---
get_bubble_periods <- function(dates, bubble_flag) {
  df <- data.frame(date = dates[-1], bubble = bubble_flag)
  df <- df %>% mutate(group = cumsum(c(1, diff(bubble)) != 0))
  periods <- df %>% filter(bubble == TRUE) %>% group_by(group) %>%
    summarise(start = first(date), end = last(date))
  return(periods)
}

bubble_periods_sp500 <- get_bubble_periods(index(lsp500), bubble_sp500)
bubble_periods_dow   <- get_bubble_periods(index(ldow), bubble_dow)

# --- PASUL 10: Grafic S&P 500 ---
plot(index(lsp500), as.numeric(lsp500), type = "l", col = "blue",
     main = "EXCF - S&P 500 (1997–2002)", xlab = "Data", ylab = "Log-preț")
lines(index(lsp500)[-1], P0_sp500, col = "red", lty = 2)
# evidențiere bulă
for(i in 1:nrow(bubble_periods_sp500)) {
  rect(bubble_periods_sp500$start[i], par("usr")[3], 
       bubble_periods_sp500$end[i], par("usr")[4],
       col = rgb(1,0,0,alpha=0.2), border = NA)
}
legend("topleft", legend = c("Log-preț", "Linia de bază EXCF", "Posibilă bulă"), 
       col = c("blue","red", rgb(1,0,0,alpha=0.2)), lty = c(1,2,NA), pch = c(NA, NA, 15))

# --- PASUL 11: Grafic Dow Jones ---
plot(index(ldow), as.numeric(ldow), type = "l", col = "blue",
     main = "EXCF - Dow Jones (1997–2002)", xlab = "Data", ylab = "Log-preț")
lines(index(ldow)[-1], P0_dow, col = "red", lty = 2)
# evidențiere bulă
for(i in 1:nrow(bubble_periods_dow)) {
  rect(bubble_periods_dow$start[i], par("usr")[3], 
       bubble_periods_dow$end[i], par("usr")[4],
       col = rgb(1,0,0,alpha=0.2), border = NA)
}
legend("topleft", legend = c("Log-preț", "Linia de bază EXCF", "Posibilă bulă"), 
       col = c("blue","red", rgb(1,0,0,alpha=0.2)), lty = c(1,2,NA), pch = c(NA, NA, 15))

############ intervalul bulelor

# --- Funcție pentru gruparea perioadelor consecutive de bulă ---
get_bubble_periods <- function(dates, bubble_flag) {
  df <- data.frame(date = dates[-1], bubble = bubble_flag)
  df <- df %>% mutate(group = cumsum(c(1, diff(bubble)) != 0))
  periods <- df %>% filter(bubble == TRUE) %>% group_by(group) %>%
    summarise(start = first(date), end = last(date))
  return(periods)
}

# --- Aplicare pentru S&P 500 ---
bubble_periods_sp500 <- get_bubble_periods(index(lsp500), bubble_sp500)
bubble_periods_sp500

# --- Aplicare pentru Dow Jones ---
bubble_periods_dow <- get_bubble_periods(index(ldow), bubble_dow)
bubble_periods_dow