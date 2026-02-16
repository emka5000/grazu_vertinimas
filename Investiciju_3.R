library(readxl)
library(dplyr)

dat <- read_excel("/Users/emilekavaliauskaite/Desktop/investiciju_teorija/grazos.xlsx")

dat <- dat %>% mutate(across(ends_with("_graza"), ~ . *100))

#Skaitinės charakteristikos

#Nerizikinga palukanu norma bus obligacijos su 2 procentais
rf <- 2

#Vidurkiai
mu1 <- mean(dat$rokiskio_graza, na.rm = TRUE)+ 4.41
mu2 <- mean(dat$vilkyskiu_graza, na.rm = TRUE)+ 4.80
mu3 <- mean(dat$zvaigzdziu_graza, na.rm = TRUE)+ 8.86

mu_vek <- matrix(c(mu1, mu2, mu3), nrow = 1, ncol = 3)

vidurkiai <- c(
  mu_rokiskis = mu1,
  mu_vilkyskiu = mu2,
  mu_zvaigzdzdes = mu3)

vidurkiai

#Dispersijos
sigma1 <- var(dat$rokiskio_graza, na.rm = TRUE)
sigma2 <- var(dat$vilkyskiu_graza, na.rm = TRUE)
sigma3 <- var(dat$zvaigzdziu_graza, na.rm = TRUE)

sigma2_vek <- matrix(c(sigma1, sigma2, sigma3), nrow = 1, ncol = 3)

dispersijos <- c(
  sigma2_rokiskis = sigma1,
  sigma2_vilkyskiu = sigma2,
  sigma2_zvaigzdes = sigma3)

dispersijos

#Kovariacijų matrica
cov12 <- cov(dat$rokiskio_graza, dat$vilkyskiu_graza)
cov13 <- cov(dat$rokiskio_graza, dat$zvaigzdziu_graza)
cov23 <- cov(dat$vilkyskiu_graza, dat$zvaigzdziu_graza)

kov_mat <- matrix(c(
  sigma1, cov12, cov13,
  cov12, sigma2, cov23,
  cov13, cov23, sigma3
), nrow = 3, ncol = 3, byrow = TRUE)

kov_mat

atv_kov_mat <- solve(kov_mat)

atv_kov_mat

#Suformuoti portfeliai
n <- nrow(atv_kov_mat)

vnt_stulp <- matrix(1, ncol = n, nrow = 1)

p <- atv_kov_mat %*% t(vnt_stulp)
a <- atv_kov_mat %*% t(mu_vek)

P <- cbind(p, a)

p <- as.numeric(vnt_stulp %*% atv_kov_mat %*% t(vnt_stulp))
a <- as.numeric(vnt_stulp %*% atv_kov_mat %*% t(mu_vek))
t <- as.numeric(mu_vek %*% atv_kov_mat %*% t(vnt_stulp))
k <- as.numeric(mu_vek %*% atv_kov_mat %*% t(mu_vek))

A <- matrix(c(p, a, t, k), nrow = 2, ncol = 2)

TR <- P %*% solve(A)

mu_0 <- seq(0, 13, length.out = 100)
rezultatai <- matrix(0, nrow = length(mu_0), ncol = n)

for (i in 1:length(mu_0)) {
  K <- matrix(c(1, mu_0[i]), nrow = 2, ncol = 1)
  
  w <- TR %*% K
  
  rezultatai[i, 1:n] <- w[, 1]
}

head(rezultatai)

m <- nrow(rezultatai)

rezultatai_su <- matrix(0, nrow = m, ncol = 5)

rezultatai_su[, 1:3] <- rezultatai

for (i in 1:m) {
  w <- matrix(rezultatai[i, ], nrow = 1, ncol = 3)
  
  rezultatai_su[i, 4] <- w %*% t(mu_vek)
  dispersija <- w %*% kov_mat %*% t(w)
  rezultatai_su[i, 5] <- as.numeric(sqrt(dispersija))
}

#Markowitz bullet
plot(rezultatai_su[, 5], rezultatai_su[, 4])

#Mažiausios dispersijos portfelis

min_var <- function(atv_kov_mat) {
  n <- nrow(atv_kov_mat)
  
  vnt_stulp <- matrix(1, ncol = n, nrow = 1)
  
  a <- atv_kov_mat %*% t(vnt_stulp)
  b <- as.numeric(vnt_stulp %*% a)
  
  return(a / b)
}

min_var_portfelis <- min_var(atv_kov_mat)

min_port_svoriai <- data.frame(
  Įmonė = c("Rokiškio", "Vilkyškių pieninė", "Pieno žvaigždės", "Suma"),
  Svoris = c(min_var_portfelis[,1], sum(min_var_portfelis)))

min_mu <- as.numeric(t(min_var_portfelis) %*% t(mu_vek))
min_sigma2 <- as.numeric(t(min_var_portfelis) %*% kov_mat %*% min_var_portfelis)

min_port_svoriai

l <- c(
  "Grąža" = min_mu,
  "Dispersija" = min_sigma2)
l

#Didžiausio pelno-rizikos koeficiento

max_sharpe <- function(atv_cov_mat, mu_vec, rf) {
  vnt_vec <- as.matrix(t(rep(1, length(mu_vec))))
  
  mu_koreguotas_vec <- t(mu_vec - rf) 
  
  a <- atv_cov_mat %*% mu_koreguotas_vec
  b <- as.numeric(vnt_vec %*% a)
  
  return(a/b)
}

max_sharpe_portfelis <- max_sharpe(atv_kov_mat, mu_vek, rf)

max_port_svoriai <- data.frame(
  Įmonė = c("Rokiškio", "Vilkyškių pieninė", "Pieno žvaigždės", "Suma"),
  Svoris = c(max_sharpe_portfelis[,1], sum(max_sharpe_portfelis))
)

max_mu <- as.numeric(t(max_sharpe_portfelis) %*% t(mu_vek))
max_sigma2 <- as.numeric(t(max_sharpe_portfelis) %*% kov_mat %*% max_sharpe_portfelis)

max_port_svoriai

k <- c(
  "Grąža" = max_mu,
  "Dispersija" = max_sigma2)
k

#Vizualizacija
opt_mu <- max_mu
opt_sigma <- sqrt(max_sigma2)

plot(rezultatai_su[, 5], rezultatai_su[, 4],
     type = "l", col = "black", lwd = 2.5,
     xlab = "Rizika (σ, %)",
     ylab = "Tikėtina grąža (μ, %)",
     main = "Efektyvioji riba ir Capital Allocation Line",
     xlim = c(0, max(rezultatai_su[, 5]) * 1.1),
     ylim = c(min(rezultatai_su[, 4]) * 0.9, 
              max(rezultatai_su[, 4]) * 1.1),
     panel.first = grid())

points(0, rf, pch = 19, col = "#90EE90", cex = 1.5)

points(sqrt(min_sigma2), min_mu, pch = 19, col = "#CA56EB", cex = 1.5)

points(opt_sigma, opt_mu, pch = 19, col = "red", cex = 1.5)

legend("topleft",
       legend = c("Suformuoti portfeliai", 
                  "Nerizikingas (rf)",
                  "Min. dispersijos portfelis",
                  "Maks. Sharpe portfelis"),
       col = c("black", "#90EE90", "#CA56EB", "red"),
       lty = c(1, NA, NA, NA),         
       pch = c(NA, 19, 19, 19),       
       lwd = c(2, NA, NA, NA),
       cex = 0.8,                          
       bg = "white")

# CAL ir efektyvumo frontas

CAL_sigma <- ((rezultatai_su[, 4] - rf) / (opt_mu - rf)) * opt_sigma

min_idx <- which.min(abs(rezultatai_su[, 5] - sqrt(min_sigma2)))

plot(rezultatai_su[, 5], rezultatai_su[, 4],
     type = "n",
     xlab = "Rizika (σ, %)",
     ylab = "Tikėtina grąža (μ, %)",
     main = "Efektyvioji riba ir Capital Allocation Line",
     xlim = c(0, max(rezultatai_su[, 5]) * 1.1),
     ylim = c(min(rezultatai_su[, 4]) * 0.9, 
              max(rezultatai_su[, 4]) * 1.1),
     panel.first = grid())

lines(rezultatai_su[1:min_idx, 5], rezultatai_su[1:min_idx, 4],
      col = "gray", lwd = 2)

lines(rezultatai_su[min_idx:nrow(rezultatai_su), 5], 
      rezultatai_su[min_idx:nrow(rezultatai_su), 4],
      col = "black", lwd = 2.5)

lines(CAL_sigma, rezultatai_su[, 4], 
      col = "red", lwd = 2, lty = 2)

points(0, rf, pch = 19, col = "#90EE90", cex = 1.5)

points(sqrt(min_sigma2), min_mu, pch = 19, col = "#CA56EB", cex = 1.5)

points(opt_sigma, opt_mu, pch = 19, col = "red", cex = 1.5)

legend("topleft",
       legend = c("Suformuoti portfeliai",
                  "Efektyvumo frontas", 
                  "CAL", 
                  "Nerizikingas (rf)",
                  "Min. dispersijos portfelis",
                  "Maks. Sharpe portfelis"),
       col = c("gray", "black", "red", "#90EE90", "#CA56EB", "red"),
       lty = c(1, 1, 2, NA, NA, NA),        
       pch = c(NA, NA, NA, 19, 19, 19),    
       lwd = c(2, 2, 2, NA, NA),
       cex = 0.8,                         
       bg = "white")

# Pasirinktas portfelis

CAL_sigma <- ((rezultatai_su[, 4] - rf) / (opt_mu - rf)) * opt_sigma

min_idx <- which.min(abs(rezultatai_su[, 5] - sqrt(min_sigma2)))

plot(rezultatai_su[, 5], rezultatai_su[, 4],
     type = "n",
     xlab = "Rizika (σ, %)",
     ylab = "Tikėtina grąža (μ, %)",
     main = "Efektyvioji riba ir Capital Allocation Line",
     xlim = c(0, max(rezultatai_su[, 5]) * 1.1),
     ylim = c(min(rezultatai_su[, 4]) * 0.9, 
              max(rezultatai_su[, 4]) * 1.1),
     panel.first = grid())

lines(rezultatai_su[1:min_idx, 5], rezultatai_su[1:min_idx, 4],
      col = "gray", lwd = 2)

lines(rezultatai_su[min_idx:nrow(rezultatai_su), 5], 
      rezultatai_su[min_idx:nrow(rezultatai_su), 4],
      col = "black", lwd = 2.5)

lines(CAL_sigma, rezultatai_su[, 4], 
      col = "red", lwd = 2, lty = 2)

points(0, rf, pch = 19, col = "#90EE90", cex = 1.5)

points(sqrt(min_sigma2), min_mu, pch = 19, col = "#CA56EB", cex = 1.5)

points(opt_sigma, opt_mu, pch = 19, col = "red", cex = 1.5)

points(rezultatai_su[88, 5], rezultatai_su[88, 4], pch = 19, col = "#FFDE59", cex = 1.5)

legend("topleft",
       legend = c("Suformuoti portfeliai",
                  "Efektyvumo frontas", 
                  "CAL", 
                  "Nerizikingas (rf)",
                  "Min. dispersijos portfelis",
                  "Maks. Sharpe portfelis",
                  "Pasirinktas portfelis"),
       col = c("gray", "black", "red", "#90EE90", "#CA56EB", "red", "#FDE59d"),
       lty = c(1, 1, 2, NA, NA, NA, NA),        
       pch = c(NA, NA, NA, 19, 19, 19, 19),    
       lwd = c(2, 2, 2, NA, NA, NA),
       cex = 0.8,                         
       bg = "white")