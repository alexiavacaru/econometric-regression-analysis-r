# PASUL 1: Instalare și încărcare pachete
packages <- c("readr", "dplyr", "ggplot2", "car", "tseries", "lmtest")  # Vector cu pachetele necesare
installed <- packages %in% rownames(installed.packages())  # Verifică dacă sunt deja instalate
if (any(!installed)) install.packages(packages[!installed])  # Instalează pachetele lipsă
invisible(lapply(packages, library, character.only = TRUE))  # Încarcă toate pachetele

# PASUL 2: Încărcare fișier .csv
date_okun <- read_csv("Date_Okun_RegresieMultipla.csv")  # Încarcă datele din fișierul CSV
date_okun <- date_okun[-1, ]  # Elimină anul 2003 (nu are Delta_Somaj calculat)

# PASUL 3: Estimare model de regresie multiplă
model <- lm(`Delta_Somaj (%)` ~ `Crestere_PIB_Real (%)` + `Salariu_Mediu_Net (RON)` + `Inflatie (%)`, data = date_okun)  # Creează modelul de regresie multiplă
summary(model)  
# Afișează coeficienții, erorile standard, valorile t, p-value și R²
# parametrul (Intercept) = -0.3054; t value = -0.941; p-value = 0.361
# interpretare: interceptul este negativ și nesemnificativ statistic (p > 0.05)
# nu are interpretare economică directă, dar este inclus în model pentru estimare completă

# parametrul Crestere_PIB_Real (%) = -0.05904; t value = -1.662; p-value = 0.116
# interpretare: o creștere a PIB-ului real cu 1% duce, în medie, la o scădere a șomajului cu 0.059 puncte procentuale
# semnul negativ este în concordanță cu Legea lui Okun
# coeficientul nu este semnificativ statistic (p = 0.116 > 0.05), dar aproape de prag

# parametrul Salariu_Mediu_Net (RON) = 0.00005774; t value = 0.492; p-value = 0.629
# interpretare: o creștere cu 1 leu a salariului mediu este asociată cu o creștere de 0.000057 puncte a ΔȘomaj
# coeficientul este foarte mic și nesemnificativ statistic (p = 0.629 > 0.05)
# impactul salariului este slab și nu poate fi susținut în acest model

# parametrul Inflatie (%) = 0.0530; t value = 1.623; p-value = 0.124
# interpretare: o creștere a inflației cu 1% duce la o creștere estimată a șomajului cu 0.053 puncte
# coeficient pozitiv, dar nesemnificativ (p = 0.124 > 0.05)
# relația sugerată nu este susținută statistic

# ecuatia modelului este:
# Delta_Somaj = -0.3054 - 0.05904 * PIB_real + 0.0000577 * Salariu + 0.0530 * Inflatie + ε

# R-squared = 0.2473 => 24.73% din variația modificării șomajului este explicată de cele trei variabile
# Adjusted R-squared = 0.1061 => puterea explicativă reală a modelului, ajustată pentru numărul de predictori
# este mai slabă, indicând un model cu capacitate predictivă modestă

# Validitatea globală a modelului:
# F-statistic = 1.752; p-value = 0.1968
# p > 0.05 => modelul NU este semnificativ ca ansamblu
# nu putem afirma că aceste variabile explică semnificativ modificarea șomajului

# PASUL 4: Reziduuri
residuuri <- model$residuals  # Salvează reziduurile într-un obiect
resid_df <- data.frame(resid = residuuri)  # Creează un data frame cu reziduurile
view(resid_df)

V. Se verifică ipotezele modelului de regresie

# PASUL 5: Teste de normalitate ale reziduurilor
shapiro.test(residuuri)  # Testul Shapiro-Wilk pentru normalitatea reziduurilor
# valoarea testului W = 0.92825 și p-value = 0.1429
# deoarece p-value > 0.05 => nu respingem H0 => acceptăm că reziduurile sunt normal distribuite
jarque.bera.test(residuuri)  # Testul Jarque-Bera pentru normalitate
# valoarea testului X² = 1.8054 și p-value = 0.4055
# p > 0.05 => nu respingem H0 => distribuția reziduurilor este compatibilă cu distribuția normală
ks.test(residuuri, "pnorm", mean(residuuri), sd(residuuri))  # Testul Kolmogorov-Smirnov compară distribuția reziduurilor cu distribuția normală teoretică
# valoarea testului D = 0.15602 și p-value = 0.6588
# p > 0.05 => respingem H0, respingem H1 => reziduuri nenormal distribuite

# PASUL 6: Histogramă cu curba normală (clopotul lui Gauss)
binwidth <- 0.3  # Setează lățimea coloanelor din histogramă
ggplot(data = resid_df, aes(x = resid)) +  # Creează graficul cu reziduuri pe axa X
  geom_histogram(binwidth = binwidth, fill = "cornflowerblue", color = "white") +  # Histogramă albastră
  stat_function(fun = function(x) dnorm(x, mean = mean(resid_df$resid), sd = sd(resid_df$resid)) * nrow(resid_df) * binwidth,
                color = "darkred", size = 1) + 
  theme_minimal() +  
  ggtitle("Histograma reziduurilor cu distribuția normală")
# Concluzie:
# Toate cele trei teste statistice de normalitate (Shapiro-Wilk, Jarque-Bera și Kolmogorov-Smirnov)
# au p-value > 0.05 => nu există dovezi semnificative pentru a respinge ipoteza de normalitate
# => putem considera că reziduurile modelului sunt normal distribuite => condiția de aplicare OLS este îndeplinită

# PASUL 7: QQ-Plot
qqPlot(model$residuals, main = "QQ-Plot Reziduuri", col = "blue")  # Grafic QQ-plot pentru evaluarea vizuală a normalității
#Graficul QQ-Plot compară distribuția reziduurilor modelului cu o distribuție normală teoretică.
#Dacă punctele se aliniază pe diagonală (linia albastră), înseamnă că erorile sunt apropiate de normalitate.
#În cazul acestui model, majoritatea punctelor urmează linia normală, cu mici abateri la extremități.
#Observațiile 17 și 10 ies puțin din zona de încredere, dar nu semnificativ.
