#testul gsadf pentru dow jones si s&p500

library(quantmod)
library(exuber)
library(dplyr)

# --- 1. Setare perioadă ---
start_date <- as.Date("1997-01-01")
end_date   <- as.Date("2002-12-31")

# --- 2. Descărcare date ---
getSymbols("^GSPC", src = "yahoo", from = start_date, to = end_date)  # S&P 500
getSymbols("^DJI",  src = "yahoo", from = start_date, to = end_date)  # Dow Jones

# --- 3. Log-preț de închidere ---
lsp500 <- log(Cl(GSPC))
ldow   <- log(Cl(DJI))

sp_vec <- as.numeric(lsp500)
dj_vec <- as.numeric(ldow)

# --- 4. Test GSADF ---
minw <- 50
gsadf_sp <- radf(sp_vec, minw = minw)
gsadf_dj <- radf(dj_vec, minw = minw)

# --- 5. Grafic S&P 500 (2-panel) ---
par(mfrow = c(2,1), mar=c(4,4,2,2))
# Panel 1: log-preț
plot(index(lsp500), sp_vec, type="l", col="black",
     main="S&P 500 (1997-2002) - Scala logaritmică", xlab="Data", ylab="Log-preț")
# Panel 2: secvența GSADF
plot(index(lsp500)[-(1:(minw-1))], gsadf_sp$GSADF, type="l", col="black",
     main="Secvența testului GSADF - S&P 500", xlab="Data", ylab="GSADF statistic")
abline(h=0, col="grey")

# --- 6. Grafic Dow Jones (2-panel) ---
par(mfrow = c(2,1), mar=c(4,4,2,2))
# Panel 1: log-preț
plot(index(ldow), dj_vec, type="l", col="black",
     main="Dow Jones (1997-2002) - Scala logaritmică", xlab="Data", ylab="Log-preț")
# Panel 2: secvența GSADF
plot(index(ldow)[-(1:(minw-1))], gsadf_dj$GSADF, type="l", col="black",
     main="Secvența testului GSADF - Dow Jones", xlab="Data", ylab="GSADF statistic")
abline(h=0, col="grey")
