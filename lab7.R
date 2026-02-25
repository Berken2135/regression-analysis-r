
# LAB 7 – Goodness of Fit, KS Test, Regression
# flats.csv & bacteria.csv aynı klasörde olmalı



# 0) Working directory kontrol (istersen comment bırak)

# setwd("BURAYA_KLASOR_YOLUNU_YAZ")  



# 1) DIE – CHI-SQUARE GOODNESS OF FIT


obs <- c(171, 200, 168, 213, 226, 222)
n <- sum(obs)

# Beklenen frekanslar (simetrik zar)
exp <- rep(n / 6, 6)#6 defa tekrar et

# Manuel chi-square istatistiği
chi_stat <- sum((obs - exp)^2 / exp) #15
p_value <- 1 - pchisq(chi_stat, df = 5) #0.06

chi_stat
p_value

# R komutu ile
chisq.test(obs) #p değerini buluyor


# 2) KS TESTS & CLT


set.seed(123)

# a) Exponential(1)
x_exp <- rexp(1000, rate = 1)

# b) KS tests, iki distrubituionın benzerliklerini buluyor 
ks.test(x_exp, "pnorm",
        mean = mean(x_exp),
        sd = sd(x_exp))

ks.test(x_exp, "pexp", rate = 1) #0.05 ten büyük olması lazım

# c) Gamma(100, 1), distributionı oluşturuyor
x_gamma <- rgamma(1000, shape = 100, scale = 1)

# d) KS tests
ks.test(x_gamma, "pnorm",
        mean = mean(x_gamma),
        sd = sd(x_gamma))

ks.test(x_gamma, "pgamma",
        shape = 100,
        scale = 1)


# 3) SHAPIRO–WILK NORMALITY TESTS (FLATS)

flats <- read.csv("~/Desktop/3th_semester_computer_science_school_projects/R_projects/lab7_Statistic/flats.csv",sep = ";")

# a) price per m2
flats$Price_per_m2 <- flats$Price/flats$Floorspace
shapiro.test(flats$Price_per_m2) #normal distributiona benzerlik pi değerne göre benzerlik olup olmadığına bakar

# b) floorspace
shapiro.test(flats$Floorspace)


# 4) LINEAR REGRESSION (FLATS)


model <- lm(Price ~ Floorspace, data = flats) #linear model oluşturuyor çizgi çiziyor işte 
summary(model)

# Scatter plot + regression line
plot(flats$Floorspace, flats$Price,
     xlab = "Floorspace (m2)",
     ylab = "Price",
     main = "Price vs Floorspace")
abline(model, col = "red")# kırmızı çizgi obline

# Residual normality, modeldeki hatalar
res <- residuals(model)
shapiro.test(res) # hataların normal distributiına benzer olup olmadığını test eder

# Mean price estimate for 80 m2,price ı buluyoruz buırda floorspace i 80 alırsak
predict(model, newdata = data.frame(Floorspace = 80))


# 5) BACTERIA – LOG & EXPONENTIAL REGRESSION

# 1) CSV'yi oku
bacteria <- read.csv(
  "~/Desktop/3th_semester_computer_science_school_projects/R_projects/lab7_Statistic/bacteria.csv",
  sep = ";",
  stringsAsFactors = FALSE
)

# 2) GERÇEK sütun isimlerini gör
names(bacteria)

# 3) Sütun isimlerini standardize et
names(bacteria) <- c("Time", "Mass")

# 4) Numeric'e çevir (virgül ondalık!)
bacteria$Time <- as.numeric(bacteria$Time)
bacteria$Mass <- as.numeric(sub(",", ".", bacteria$Mass))

# 5) Kontrol
str(bacteria)

# a) Scatter plot,bakterilerin zamanla kütlelerinin artması
plot(bacteria$Time, bacteria$Mass,
     xlab = "Time",
     ylab = "Mass",
     main = "Bacteria Growth")

# b) Log-linear model, kütleyi logaritmaya alıp linear ilişki kuruyor
log_model <- lm(log(Mass) ~ Time, data = bacteria)
summary(log_model)

# c) Exponential regression prediction,t 100 saniye sonraki kütlesi
T <- 100
#o değerdeki karşılığını bulma predict
log_pred <- predict(log_model,
                    newdata = data.frame(Time = T))
mass_pred <- exp(log_pred) #orijinal değerini bulmak içinde exponantional yapıyoruz

mass_pred