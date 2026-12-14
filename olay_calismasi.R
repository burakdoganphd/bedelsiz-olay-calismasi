# =====================================================================
#  Borsa İstanbul'da 2024 bedelsiz bölünmeleri: bir olay çalışması
#  Kitap bölümü ek kodu. Yalnızca temel R (base R) kullanılır.
# ---------------------------------------------------------------------
#  Çalışma klasörü proje klasörüdür. Gerekli dosyalar:
#    veri/olaylar_2024.csv                   olay listesi (paylaşılır)
#    veri/sermaye_artirimlari_2022_2025.csv  aynı şirketlerin diğer
#                                            sermaye artırımları (paylaşılır)
#    veri/fiyat/<SEMBOL>.txt                 Matriks günlük fiyatları
#                                            (lisanslı veri, paylaşılmaz)
#    veri/fiyat/XU100.txt, XUTUM.txt         piyasa endeksleri
#  Çıktılar cikti/ klasörüne yazılır.
# =====================================================================

# ---- 0. Ayarlar ------------------------------------------------------
tahmin_pen   <- c(-260, -21)   # tahmin penceresi: 240 işlem günü
olay_pen     <- c(-20, 20)     # olay penceresi: 41 işlem günü
en_az_gozlem <- 120            # tahmin penceresinde gereken en az getiri
en_az_ortak  <- 60             # iki olayın korelasyonu için en az ortak gün
gunler    <- -260:260                           # olaya göre işlem günü
olay_gunu <- gunler >= olay_pen[1] & gunler <= olay_pen[2]
dir.create("cikti", showWarnings = FALSE)

# ---- 1. Veriyi okuma -------------------------------------------------
fiyat_oku <- function(dosya) {
  x <- read.csv(file.path("veri", "fiyat", dosya))
  data.frame(tarih = as.Date(x$DATE, format = "%d.%m.%Y"), kapanis = x$CLOSE)
}

# Ana takvim XU100'ün işlem günleridir. Fiyatı olmayan gün NA olur ve
# getiri yalnızca art arda iki günün fiyatı varsa hesaplanır.
takvim <- fiyat_oku("XU100.txt")$tarih
getiri <- function(dosya) {
  f <- fiyat_oku(dosya)
  p <- f$kapanis[match(takvim, f$tarih)]
  c(NA, p[-1] / p[-length(p)] - 1)            # basit getiri
}
# Bir tarihin takvimdeki sırası (tatil günüyse sonraki işlem günü)
sira <- function(t) findInterval(as.numeric(t), as.numeric(takvim),
                                 left.open = TRUE) + 1

olaylar <- read.csv("veri/olaylar_2024.csv")
olaylar$bolunme_tarihi <- as.Date(olaylar$bolunme_tarihi)
diger <- read.csv("veri/sermaye_artirimlari_2022_2025.csv")
diger$k <- sira(as.Date(diger$tarih))

# Aynı gün bedelli artırım da yapılan olay iki olayı birden taşır: çıkarılır
cat("Bedelli artırımla aynı gün:", olaylar$sembol[olaylar$bedelli_yuzde > 0], "\n")
olaylar <- olaylar[olaylar$bedelli_yuzde == 0, ]

R      <- sapply(unique(olaylar$fiyat_dosyasi), getiri)   # gün x şirket
piyasa <- list(XU100 = getiri("XU100.txt"), XUTUM = getiri("XUTUM.txt"))
k      <- sira(olaylar$bolunme_tarihi)                     # olay günü sırası
stopifnot(all(takvim[k] == olaylar$bolunme_tarihi))       # hepsi işlem günü

# ---- 2. Normal getiri modelleri --------------------------------------
# Beklenen getiri X %*% b ile yazılır; modeller tasarım matrisinde ayrışır.
tasarim <- function(d, model) {
  switch(model,
    piyasa   = cbind(1, d$rm),                          # piyasa modeli
    dimson   = cbind(1, d$rm_once, d$rm, d$rm_sonra),   # Dimson (1979)
    ortalama = matrix(1, nrow(d), 1),                   # sabit ortalama
    duzeltme = matrix(0, nrow(d), 0))                   # piyasaya göre
}

olay_hesapla <- function(j, model, rm, tg) {           # tg: tahmin günleri
  i <- k[j] + gunler                                    # takvim sıraları
  d <- data.frame(r = R[i, olaylar$fiyat_dosyasi[j]], rm = rm[i],
                  rm_once = rm[i - 1], rm_sonra = rm[i + 1])
  # Aynı şirketin başka bir sermaye artırımının ±20 günü tahminden çıkar
  baska <- diger$k[diger$fiyat_dosyasi == olaylar$fiyat_dosyasi[j] &
                   diger$k != k[j]]
  maske <- rep(FALSE, length(i))
  for (k2 in baska) maske <- maske | (tg & abs(i - k2) <= olay_pen[2])
  d$r[maske] <- NA
  y  <- if (model == "duzeltme") d$r - d$rm else d$r
  X  <- tasarim(d, model)
  ok <- tg & !is.na(y) & complete.cases(X)
  L1 <- sum(ok)
  if (L1 < en_az_gozlem) return(NULL)
  if (ncol(X) > 0) {                                    # EKK tahmini
    XtX_ters <- solve(crossprod(X[ok, , drop = FALSE]))
    b  <- XtX_ters %*% crossprod(X[ok, , drop = FALSE], y[ok])
    ar <- y - drop(X %*% b)
    sdf <- L1 - ncol(X)                                 # serbestlik derecesi
    sigma2 <- sum(ar[ok]^2) / sdf
    V  <- sigma2 * XtX_ters                             # katsayı kovaryansı
    h  <- rowSums((X %*% V) * X)                        # tahmin hatası x'Vx
  } else {                                              # parametre yok
    b <- NA; ar <- y; sdf <- L1 - 1
    sigma2 <- var(y[ok]); V <- matrix(0, 0, 0); h <- rep(0, nrow(d))
  }
  ar[(tg & !ok) | !(tg | olay_gunu)] <- NA              # kullanılmayan günler
  s2 <- sigma2 + ifelse(olay_gunu, h, 0)                # olay günü varyansı
  list(ar = ar, s2 = s2, sigma2 = sigma2, L1 = L1, sdf = sdf, V = V,
       X = X[olay_gunu, , drop = FALSE], i = i, r = d$r,
       beta = if (model == "piyasa") b[2] else NA, kirli = any(maske))
}

# ---- 3. Test girdileri -----------------------------------------------
hazirla <- function(s) {
  N <- nrow(s$AR)
  # Sıra testi: tahmin artıkları ve olay günü SAR'ları şirket içinde sıralanır
  z <- s$AR / sqrt(s$S2)
  K <- t(apply(z, 1, rank, na.last = "keep"))
  U <- K / (rowSums(!is.na(z)) + 1) - 0.5               # standart sıralar
  s$Ubar <- colMeans(U, na.rm = TRUE)
  Nt <- colSums(!is.na(U))
  s$S_U  <- sqrt(mean((Nt / N * s$Ubar^2)[Nt > 0]))
  # İşaret testi: tahmin penceresinde pozitif artık oranı
  s$p <- mean(rowMeans(s$AR[, s$tg] > 0, na.rm = TRUE))
  # Kesitsel korelasyon: tahmin artıkları takvim günlerine yerleştirilir
  bas <- min(s$i)
  E <- matrix(NA, N, max(s$i) - bas + 1)
  for (j in 1:N) E[j, s$i[j, s$tg] - bas + 1] <- s$AR[j, s$tg]
  A <- 1 * !is.na(E)
  rho <- suppressWarnings(cor(t(E), use = "pairwise.complete.obs"))
  rho[A %*% t(A) < en_az_ortak | is.na(rho)] <- 0
  diag(rho) <- 1
  s$rho <- rho
  s
}

analiz <- function(model = "piyasa", endeks = "XU100", tahmin = tahmin_pen) {
  tg <- gunler >= tahmin[1] & gunler <= tahmin[2]
  liste <- lapply(seq_len(nrow(olaylar)), olay_hesapla,
                  model = model, rm = piyasa[[endeks]], tg = tg)
  tut <- !sapply(liste, is.null)
  liste <- liste[tut]
  al <- function(a) t(sapply(liste, `[[`, a))
  hazirla(list(olay = olaylar[tut, ], k = k[tut], tg = tg,
               AR = al("ar"), S2 = al("s2"), r = al("r"), i = al("i"),
               sigma2 = sapply(liste, `[[`, "sigma2"),
               L1 = sapply(liste, `[[`, "L1"), sdf = sapply(liste, `[[`, "sdf"),
               beta = sapply(liste, `[[`, "beta"),
               kirli = sapply(liste, `[[`, "kirli"),
               V = lapply(liste, `[[`, "V"), X = lapply(liste, `[[`, "X")))
}

alt_orneklem <- function(s, sec) {
  for (a in c("AR", "S2", "r", "i")) s[[a]] <- s[[a]][sec, , drop = FALSE]
  for (a in c("k", "sigma2", "L1", "sdf", "beta", "kirli", "V", "X")) s[[a]] <- s[[a]][sec]
  s$olay <- s$olay[sec, ]
  hazirla(s)
}

# ---- 4. Testler: [a, b] penceresi ------------------------------------
car_hesapla <- function(s, a, b)
  rowSums(s$AR[, gunler >= a & gunler <= b, drop = FALSE])

pencere <- function(s, a, b) {
  N   <- nrow(s$AR)
  sec <- gunler >= a & gunler <= b
  L   <- sum(sec)
  car <- car_hesapla(s, a, b)
  # CAR varyansı: L * sigma^2 + g'Vg (g: penceredeki x'lerin toplamı)
  osec <- sec[olay_gunu]
  var_car <- sapply(1:N, function(j) {
    g <- colSums(s$X[[j]][osec, , drop = FALSE])
    L * s$sigma2[j] + if (length(g)) drop(g %*% s$V[[j]] %*% g) else 0
  })
  scar <- car / sqrt(var_car)
  # Kolari-Pynnönen: pencereler takvimde örtüştüğü ölçüde korelasyon taşır
  W    <- pmax(0, L - abs(outer(s$k, s$k, "-"))) / L
  rbar <- (sum(s$rho * W) - N) / (N * (N - 1))
  t_bmp <- mean(scar) / (sd(scar) / sqrt(N))
  c(N        = N,
    CAAR     = 100 * mean(car),
    t_kes    = mean(car) / (sd(car) / sqrt(N)),
    z_patell = sum(scar) / sqrt(sum(s$sdf / (s$sdf - 2))),
    t_bmp    = t_bmp,
    r_ort    = rbar,
    t_kp     = t_bmp * sqrt((1 - rbar) / (1 + (N - 1) * rbar)),
    z_sira   = sum(s$Ubar[sec]) / (sqrt(L) * s$S_U),
    pozitif  = 100 * mean(car > 0),
    z_isaret = (sum(car > 0) - N * s$p) / sqrt(N * s$p * (1 - s$p)))
}
tablo <- function(s, pen) {
  x <- t(sapply(pen, function(p) pencere(s, p[1], p[2])))
  rownames(x) <- sapply(pen, function(p) sprintf("[%+d,%+d]", p[1], p[2]))
  x
}

# ---- 5. Ana analiz: piyasa modeli, XU100 -----------------------------
ana <- analiz("piyasa", "XU100")
N <- nrow(ana$AR)
cat("Analize giren olay:", N, " şirket:", length(unique(ana$olay$fiyat_dosyasi)), "\n")
cat("Tahmin gözlemi (en az / medyan):", min(ana$L1), median(ana$L1), "\n")
cat("Beta özeti:\n"); print(summary(ana$beta))
cat("Aynı güne düşen olay sayıları (gün sayısı):\n"); print(table(table(ana$k)))
cat("Aylara göre olay:\n"); print(table(format(ana$olay$bolunme_tarihi, "%m")))
cat("Ortalama korelasyon (tüm çiftler):",
    round((sum(ana$rho) - N) / (N * (N - 1)), 4), "\n")
cat("Tahmin penceresinde aynı şirketin başka artırımı olan olay:", sum(ana$kirli), "\n")
cat("Pencerelerdeki en büyük mutlak getiri:", max(abs(ana$r), na.rm = TRUE), "\n")

gunluk <- tablo(ana, lapply(-5:5, function(g) c(g, g)))
pen    <- list(c(-20, -1), c(-5, -1), c(0, 0), c(0, 1), c(0, 5), c(1, 20), c(-20, 20))
kumul  <- tablo(ana, pen)
print(round(gunluk, 3)); print(round(kumul, 3))
write.csv(round(gunluk, 4), "cikti/tablo_gunluk.csv")
write.csv(round(kumul, 4), "cikti/tablo_pencere.csv")

# Grafik için: -20'den başlayan CAAR ve standart hatası
seri <- t(sapply(-20:20, function(g) {
  car <- car_hesapla(ana, -20, g)
  c(gun = g, AAR = 100 * mean(ana$AR[, gunler == g]),
    CAAR = 100 * mean(car), se = 100 * sd(car) / sqrt(N))
}))
write.csv(round(seri, 4), "cikti/caar_seri.csv", row.names = FALSE)

# ---- 6. Fiyat limitleri: tavan ve taban günleri ----------------------
r0 <- ana$r[, gunler == 0]
cat("Olay günü taban (<= -%9,5):", sum(r0 <= -0.095), " tavan (>= %9,5):", sum(r0 >= 0.095), "\n")
tavan_orani <- function(sec) 100 * mean(ana$r[, sec] >= 0.095, na.rm = TRUE)
cat("Tavan günü oranı (%): tahmin", round(tavan_orani(ana$tg), 2),
    " [-20,-1]", round(tavan_orani(gunler >= -20 & gunler <= -1), 2),
    " [+1,+20]", round(tavan_orani(gunler >= 1 & gunler <= 20), 2), "\n")

# ---- 7. Bedelsiz oranına göre ayrışma --------------------------------
oran <- ana$olay$bedelsiz_yuzde
yuksek <- oran > median(oran)
cat("Medyan bedelsiz oranı:", median(oran), " düşük:", sum(!yuksek), " yüksek:", sum(yuksek), "\n")
pen_oran <- list(c(-20, -1), c(0, 0), c(0, 5), c(1, 20))
dusuk_t  <- tablo(alt_orneklem(ana, !yuksek), pen_oran)
yuksek_t <- tablo(alt_orneklem(ana, yuksek), pen_oran)
fark <- sapply(pen_oran, function(p) {
  car <- car_hesapla(ana, p[1], p[2])
  tt  <- t.test(car[yuksek], car[!yuksek])       # Welch testi
  c(fark = 100 * diff(rev(tt$estimate)), t = unname(tt$statistic), p = tt$p.value)
})
colnames(fark) <- rownames(dusuk_t)
print(round(dusuk_t, 3)); print(round(yuksek_t, 3)); print(round(fark, 3))
write.csv(round(rbind(dusuk = dusuk_t[, c("N", "CAAR", "t_bmp")],
                      yuksek = yuksek_t[, c("N", "CAAR", "t_bmp")]), 4),
          "cikti/tablo_oran.csv")
write.csv(round(t(fark), 4), "cikti/tablo_oran_fark.csv")

# CAR'ın düzeltme oranına regresyonu (HC1 standart hataları elle)
hc1 <- function(y, x) {
  X <- cbind(1, x); n <- length(y)
  b <- solve(crossprod(X), crossprod(X, y)); e <- drop(y - X %*% b)
  B <- solve(crossprod(X))
  V <- B %*% crossprod(X * e) %*% B * n / (n - 2)
  c(b = b[2], se = sqrt(V[2, 2]), t = b[2] / sqrt(V[2, 2]))
}
for (p in pen_oran) {
  cat(sprintf("CAR[%+d,%+d] ~ ln(düzeltme oranı): ", p[1], p[2]))
  print(round(hc1(100 * car_hesapla(ana, p[1], p[2]), log(ana$olay$duzeltme_orani)), 3))
}

# ---- 8. Sağlamlık: endeks ve model seçimi ----------------------------
# Son satırda tahmin penceresi olaydan sonraya alınır: [+21, +260]
modeller <- list(c("piyasa", "XU100", "once"), c("piyasa", "XUTUM", "once"),
                 c("dimson", "XU100", "once"), c("duzeltme", "XU100", "once"),
                 c("ortalama", "XU100", "once"), c("piyasa", "XU100", "sonra"))
saglam <- do.call(rbind, lapply(modeller, function(m) {
  tp <- if (m[3] == "sonra") c(21, 260) else tahmin_pen
  s  <- analiz(m[1], m[2], tp)
  x  <- tablo(s, pen_oran)
  data.frame(model = paste(m, collapse = "/"), pencere = rownames(x),
             N = x[, "N"], CAAR = x[, "CAAR"], t_bmp = x[, "t_bmp"], z_sira = x[, "z_sira"])
}))
print(saglam, digits = 3, row.names = FALSE)
write.csv(saglam, "cikti/tablo_saglamlik.csv", row.names = FALSE)
