######################################################################################################################################
#  1 uzd:
#  Teksto redaktoriumi iš duomenų failo experiment.dat iškirpkite savo varianto duomenis ir įrašykite į duomenų failą
#  experimentN.dat. Importuokite duomenų failą experimentN.dat į R ir sukurkite duomenų matricą experiment_REG_N su kintamaisiais
#  X, Y1, Y2 ir Y3; čia N – varianto numeris.
#
#  |-------------|----------------------------|-------|----------|
#  | Pavadinimas | Aprašymas                  | Tipas | Pozicijos|
#  |-------------|----------------------------|-------|----------|
#  | X           | Nepriklausomas kintamasis  | N     | 1-8      |
#  | Y1          | Priklausomas kintamasis    | N     | 10-20    |
#  | Y2          | Priklausomas kintamasis    | N     | 22-32    |
#  | Y3          | Priklausomas kintamasis    | N     | 34-44    |
#  |-------------|----------------------------|-------|----------|
#
#  |------------|-------------------|-------------------------------------|------------------|
#  | Kintamasis | Reikšmė           | Aprašymas                           | Matavimo vienetai|
#  |------------|-------------------|-------------------------------------|------------------|
#  | X          | Laikas            | Eksperimento ar proceso trukmė      | min              |
#  | Y1         | Temperatūra       | Sistemos temperatūra laikui bėgant  | °C               |
#  | Y2         | Slėgis            | Sistemos vidinis slėgis             | Pa               |
#  | Y3         | Reakcijos greitis | Cheminės reakcijos vyksmo greitis   | mol/s            |
#  |------------|-------------------|-------------------------------------|------------------|
#
#  - Teksto redaktoriumi iš duomenų failo experiment.dat (Experiment_1_50.dat) iškirpkite 19 varianto duomenis.
#  - Iškirptus duomenis įrašykite į duomenų failą experiment19.dat.
#  - Importuokite duomenų failą experiment19.dat į R.
#  - Sukurkite duomenų matricą experiment19 su kintamaisiais X, Y1, Y2 ir Y3.
######################################################################################################################################

#  - Teksto redaktoriumi iš duomenų failo experiment.dat (Experiment_1_50.dat) iškirpkite 19 varianto duomenis.
#  - Iškirptus duomenis įrašykite į duomenų failą experiment19.dat.
#  - Importuokite duomenų failą experiment19.dat į R.
#  - Sukurkite duomenų matricą experiment19 su kintamaisiais X, Y1, Y2 ir Y3.

experiment19 <- readLines("Experiment_1_50.dat")[402:421]
writeLines(experiment19, "experiment19.dat")
experiment19 <- read.table("experiment19.dat", header = FALSE)
names(experiment19) <- c("x1", "y1", "y2", "y3")
str(experiment19)
head(experiment19)


######################################################################################################################################
# Jei yra failas vinoje eiluteje:
# laikas,greitis,aukstis
# 5,13,7

# data <- read.csv("failas.csv", header = FALSE)
# data <- read.csv(text = data$V1)
# data$greitis





######################################################################################################################################
#  2 uzd:
#  Atlikite kintamųjų X, Y1, Y2 ir Y3 koreliacinę analizę, apskaičiuokite Pirsono arba Spirmeno koreliacijos koeficientus ir
#  įvertinkite jų reikšmingumą populiacijoje). Tarp kurių iš jų ryšys silpniausias, tarp kurių stipriausias? Parašykite glaustas
#  išvadas.
#
#  - Nubraižykite kintamųjų x1, y1, y2, y3 sklaidos diagramų matricą.
#  - Patikrinkite kiekvieno kintamojo normalumą Q-Q diagramomis.
#  - Patikrinkite kiekvieno kintamojo normalumą Shapiro–Wilko testu.
#  - Pagal normalumo patikrą apskaičiuokite Pirsono arba Spirmeno koreliacijos koeficientų matricą.
#  - Įvertinkite koreliacijos koeficientų reikšmingumą populiacijoje.
######################################################################################################################################

######################################################################################################################################
#  - Nubraižykite kintamųjų x1, y1, y2, y3 sklaidos diagramų matricą.
#
# • Sklaidos diagramoje vertinama:
#     ◦ forma: tiesinis ryšys (taškai apie tiesę) ar kreivinis;
#     ◦ kryptis: teigiama (vienam didėjant, kitas didėja) ar neigiama (kitas mažėja);
#     ◦ išskirtys - nuo kitų nutolę taškai.
# • Monotoninis ryšys - vienam kintamajam didėjant, kitas visada didėja (arba visada mažėja), nebūtinai tiesiškai.
# • Koreliacijos koeficientas matuoja ryšio kryptį ir stiprumą: Pirsono r - tiesinio, Spirmeno rS - monotoninio ryšio.
######################################################################################################################################
# • pairs() - sklaidos diagrama kiekvienai kintamųjų porai:
#     ◦ pch = 19 - taškų forma (užpildyti apskritimai);
#     ◦ col = adjustcolor('steelblue', alpha.f = 0.65) - spalva; alpha.f - permatomumas nuo 0 (permatoma) iki 1 (nepermatoma),
#       kad matytųsi persidengę taškai;
#     ◦ main - antraštė; cex = 0.65 - taškų dydis (numatytasis 1); cex.labels = 0.9 - kintamųjų vardų dydis.
######################################################################################################################################
pairs(experiment19, pch = 19, col = adjustcolor('steelblue', alpha.f = 0.65),
      main = 'Keturiu kintamuju sklaidos diagramu matrica',
      cex = 0.65, cex.labels = 0.9)




######################################################################################################################################
#  - Patikrinkite kiekvieno kintamojo normalumą Q-Q diagramomis.
#
######################################################################################################################################
# • par(mfrow = c(2, 2)) - padalina grafikų langą į 2 eilutes ir 2 stulpelius.
######################################################################################################################################
par(mfrow = c(2, 2))

qqnorm(experiment19$x1, main = "x1 Q-Q diagrama")
qqline(experiment19$x1, col = "red")

qqnorm(experiment19$y1, main = "y1 Q-Q diagrama")
qqline(experiment19$y1, col = "red")

qqnorm(experiment19$y2, main = "y2 Q-Q diagrama")
qqline(experiment19$y2, col = "red")

qqnorm(experiment19$y3, main = "y3 Q-Q diagrama")
qqline(experiment19$y3, col = "red")



######################################################################################################################################
#  - Patikrinkite kiekvieno kintamojo normalumą Shapiro–Wilko testu.
######################################################################################################################################
shapiro.test(experiment19$x1)
shapiro.test(experiment19$y1)
shapiro.test(experiment19$y2)
shapiro.test(experiment19$y3)

######################################################################################################################################
#  - Pagal normalumo patikrą apskaičiuokite Pirsono arba Spirmeno koreliacijos koeficientų matricą.
#
# • Koeficientas renkamas pagal normalumą:
#     ◦ Pirsono reikšmingumo testas reikalauja dvimačio normaliojo (X, Y) skirstinio:
#         • X atskirai ir Y atskirai turi normalųjį skirstinį;
#         • sklaidos diagramoje jų taškai sudaro elipsės formos debesį, kuris tankiausias centre ir tolygiai retėja į visas puses;
#         • ryšys tarp X ir Y yra tiesinis.
#     ◦ r - imties Pirsono koreliacijos koeficientas, rodo tiesinio ryšio tarp X ir Y kryptį ir stiprumą imtyje:
#     ◦ ρ - populiacijos Pirsono koreliacijos koeficientas, rodo tikrąjį tiesinio ryšio tarp X ir Y stiprumą ir kryptį visoje 
#           populiacijoje
#     ◦ Spirmeno koeficientui normalumo nereikia.
#
# • monotoniskumas - vienam kintamajam didėjant, kitas vis didėja (teigiamas ryšys) arba vis mažėja (neigiamas ryšys)
# • rS - imties Spirmeno koeficientas: Pirsono koreliacija tarp rangų (rangas - reikšmės vieta, surikiavus didėjančiai).
# • −1 ≤ rS ≤ 1: rS > 0 - teigiamas, rS < 0 - neigiamas monotoninis ryšys; kuo |rS| arčiau 1, tuo ryšys stipresnis:
#
#  |---------------|--------------------|
#  | |rS|          | Ryšio stiprumas    |
#  |---------------|--------------------|
#  | 0 – 0.20      | labai silpnas      |
#  | 0.20 – 0.40   | silpnas            |
#  | 0.40 – 0.60   | vidutinio stiprumo |
#  | 0.60 – 0.80   | stiprus            |
#  | 0.80 – 1      | labai stiprus      |
#  |---------------|--------------------|
#
######################################################################################################################################
round(cor(experiment19, method = 'spearman'), 3)



######################################################################################################################################
#  - Įvertinkite koreliacijos koeficientų reikšmingumą populiacijoje.
#
# • ρS - populiacijos Spirmeno koeficientas: monotoninio ryšio tarp dviejų kintamųjų kryptis ir stiprumas visoje populiacijoje
# • Kiekvienai porai: H0: ρS = 0 (monotoninio ryšio populiacijoje nėra), Ha: ρS ≠ 0 (yra).
# • Spirmeno testui stebėjimai (eilutes) turi būti nepriklausomos.
######################################################################################################################################
# • psych::corr.test() - visų porų koreliacijos koeficientai ir jų p reikšmės:
#     ◦ psych:: - paketas, iš kurio imama funkcija;
#     ◦ adjust = "none" - p nekoreguojamos dėl daugkartinių palyginimų (kiekviena pora tikrinama atskirai);
#     ◦ ci = FALSE - be pasikliautinųjų intervalų.
# • $p - p reikšmių matrica iš rezultato.
# • signif(..., 3) - 3 reikšminiai skaitmenys (maži skaičiai netampa nuliu, kaip su round()).
######################################################################################################################################
# • populiacijos Spirmeno koeficiento (ρS) p reiksmes, H0: ρS = 0, apie ρS galim spresti is praito zingsnio gauto rS
# • Jei H0 atmetame (p < 0.05), tada ta pora monotoniškai susijusi ne tik imtyje, bet ir visoje populiacijoje
######################################################################################################################################
library(psych)

experiment19_spirmenoRezultatai <- psych::corr.test(experiment19, method = "spearman", adjust = "none", ci = FALSE)
signif(experiment19_spirmenoRezultatai$p, 3)






######################################################################################################################################
#  3 uzd:
#  Nubraižykite nepriklausomo kintamojo X ir priklausomų kintamųjų Y1, Y2 ir Y3 taškų sklaidos diagramas: X su Y1, X su Y2 ir
#  X su Y3. Ištiesinimo metodu parinkite regresijos funkcijų Y1 = a1 + b1X, Y2 = a2 + b2X, Y3 = a3 + b3X analizines išraiškas
#  (be koeficientų a ir b skaitinių reikšmių). Pateikite galutinę kiekvieno modelio funkcinę išraišką. Pateikite ištiesintų
#  rezultatų grafikus.
#  Pastaba: trims tiesinės vienalypės regresinės analizės modeliams naudokite labiausiai duomenų taškų sklaidos diagramas
#  "ištiesinusias" funkcijas.
#
#  - Nubraižykite x1 su y1, x1 su y2 ir x1 su y3 taškų sklaidos diagramas.
#  - Ištiesinimo metodu parinkite y1 regresijos funkcijos analizinę išraišką.
#  - Ištiesinimo metodu parinkite y2 regresijos funkcijos analizinę išraišką.
#  - Ištiesinimo metodu parinkite y3 regresijos funkcijos analizinę išraišką.
#  - Pateikite ištiesintų rezultatų grafikus.
######################################################################################################################################


######################################################################################################################################
#  - Nubraižykite x1 su y1, y2, y3 taškų sklaidos diagramas.
#
# • Regresijos funkcijos analizinė išraiška parenkama pagal (xi, yi) sklaidos diagramą:
#     ◦ jei sąlyginio Y vidurkio (populiacijos objektų su konkrečia X reikšme Y vidurkio) tendenciją aprašo tiesė -
#       tiesinė regresija Y = a + bX;
#     ◦ jei ryšys netiesinis - ištiesinimo metodas (kintamieji transformuojami, kad ryšys taptų tiesinis).
######################################################################################################################################
# • lm(y1 ~ x1, data = experiment19) - tiesinės regresijos modelis; y1 ~ x1: y1 priklauso nuo x1.
# • abline() - įbrėžia modelio tiesę.
######################################################################################################################################
# • 3 sklaidos diagramos: x1 su y1, y2 ir y3.
######################################################################################################################################
par(mfrow = c(1, 3))

plot(experiment19$x1, experiment19$y1,
     main = "x1 ir y1 sklaidos diagrama",
     xlab = "x1 (laikas, min)",
     ylab = "y1 (temperatura, C)",
     pch = 19,
     col = "steelblue")
abline(lm(y1 ~ x1, data = experiment19), col = "red", lwd = 2)

plot(experiment19$x1, experiment19$y2,
     main = "x1 ir y2 sklaidos diagrama",
     xlab = "x1 (laikas, min)",
     ylab = "y2 (slegis, Pa)",
     pch = 19,
     col = "steelblue")
abline(lm(y2 ~ x1, data = experiment19), col = "red", lwd = 2)

plot(experiment19$x1, experiment19$y3,
     main = "x1 ir y3 sklaidos diagrama",
     xlab = "x1 (laikas, min)",
     ylab = "y3 (reakcijos greitis, mol/s)",
     pch = 19,
     col = "steelblue")
abline(lm(y3 ~ x1, data = experiment19), col = "red", lwd = 2)



######################################################################################################################################
#  - Ištiesinimo metodu parinkite y1 regresijos funkcijos analizinę išraišką (kokio tipo funkcija geriausiai aprašo y1
#    priklausomybę nuo x1).
#
# • Transformacijos:
#  |---------------------------------|------------------------|--------------------------------|
#  | Ašys (vertikali ir horizontali) | Tiesinė forma          | Pradinė funkcija               |
#  |---------------------------------|------------------------|--------------------------------|
#  | Y ir X                          | Y = a + b·X            | tiesinė Y = a + b·X            |
#  | Y ir ln(X)                      | Y = a + b·ln(X)        | logaritminė Y = a + b·ln(X)    |
#  | ln(Y) ir X                      | ln(Y) = a + b·X        | rodiklinė Y = e^(a + b·X)      |
#  | ln(Y) ir ln(X)                  | ln(Y) = a + b·ln(X)    | laipsninė Y = e^a · X^b        |
#  | 1/Y ir X                        | 1/Y = a + b·X          | atvirkštinė Y = 1 / (a + b·X)  |
#  | 1/Y ir 1/X                      | 1/Y = a + b·(1/X)      | racionalioji Y = X / (a·X + b) |
#  |---------------------------------|------------------------|--------------------------------|
# • Logaritmui reikia teigiamų reikšmių, atvirkštiniam dydžiui - nenulinių.
# • Geriausia transformacija: grafiškai - taškai arčiausiai tiesės, skaitiškai - didžiausias |r|.
######################################################################################################################################
# • paste() - sujungia tekstus per tarpą (paste(y, "ir x1") → "y1 ir x1"), paste0() - be tarpo (→ "ln(y1)").
# • log() - natūrinis logaritmas ln.
# • cor(x, y) - vienas koeficientas; be method - Pirsono r.
######################################################################################################################################
# • Virš kiekvieno skaičiaus - transformacija, po juo - jos r.
######################################################################################################################################
for (y in c("y1", "y2", "y3")) 
{
  experiment19_y <- experiment19[[y]]
  par(mfrow = c(2, 3))
  
  plot(experiment19$x1, experiment19_y,
       main = paste(y, "ir x1"), xlab = "x1", ylab = y, pch = 19, col = "steelblue")
  plot(log(experiment19$x1), experiment19_y,
       main = paste(y, "ir ln(x1)"), xlab = "ln(x1)", ylab = y, pch = 19, col = "steelblue")
  plot(experiment19$x1, log(experiment19_y),
       main = paste0("ln(", y, ") ir x1"), xlab = "x1", ylab = paste0("ln(", y, ")"), pch = 19, col = "steelblue")
  plot(log(experiment19$x1), log(experiment19_y),
       main = paste0("ln(", y, ") ir ln(x1)"), xlab = "ln(x1)", ylab = paste0("ln(", y, ")"), pch = 19, col = "steelblue")
  plot(experiment19$x1, 1 / experiment19_y,
       main = paste0("1/", y, " ir x1"), xlab = "x1", ylab = paste0("1/", y), pch = 19, col = "steelblue")
  plot(1 / experiment19$x1, 1 / experiment19_y,
       main = paste0("1/", y, " ir 1/x1"), xlab = "1/x1", ylab = paste0("1/", y), pch = 19, col = "steelblue")
  
  cat("\nY =", y, "\n")
  print(round(c("Y ~ x1"         = cor(experiment19$x1, experiment19_y),
                "Y ~ ln(x1)"     = cor(log(experiment19$x1), experiment19_y),
                "ln(Y) ~ x1"     = cor(experiment19$x1, log(experiment19_y)),
                "ln(Y) ~ ln(x1)" = cor(log(experiment19$x1), log(experiment19_y)),
                "1/Y ~ x1"       = cor(experiment19$x1, 1 / experiment19_y),
                "1/Y ~ 1/x1"     = cor(1 / experiment19$x1, 1 / experiment19_y)), 4))
  cat("\n")
}




######################################################################################################################################
#  4 uzd:
#  Raskite 3 punkte sudarytų modelių tiesinės regresijos lygčių koeficientų taškinius įverčius ir 0,95 pasikliautinuosius
#  intervalus. Apskaičiuokite apibrėžtumo koeficientus, standartines regresijos paklaidas. Išvadas formuokite kiekvienam modeliui
#  atskirai.
#
#  - Sudarykite 3 punkte parinktų y1, y2 ir y3 tiesinės regresijos modelius.
#  - Raskite modelių koeficientų taškinius įverčius.
#  - Raskite modelių koeficientų 0,95 pasikliautinuosius intervalus.
#  - Apskaičiuokite modelių apibrėžtumo koeficientus.
#  - Apskaičiuokite modelių standartines regresijos paklaidas.
######################################################################################################################################
#  - Sudarykite 3 punkte parinktų y1, y2 ir y3 tiesinės regresijos modelius.
#
# • Modelis Y = a + b·X + ε:
#     ◦ a (laisvasis narys) - sąlyginis Y vidurkis, kai X = 0;
#     ◦ b (krypties koeficientas) - sąlyginio Y vidurkio pokytis, X padidėjus vienetu;
#     ◦ ε - nestebima atsitiktinė paklaida.
# • a ir b randami mažiausių kvadratų metodu (MKM): minimizuojama liekanų (stebėto Y ir prognozės skirtumų) kvadratų suma.
# • Modeliai pagal 3 punkto transformacijas: ln(y1) = a1 + b1·x1 + ε; y2 = a2 + b2·ln(x1) + ε; ln(y3) = a3 + b3·ln(x1) + ε.
######################################################################################################################################
y1_modelis <- lm(log(y1) ~ x1, data = experiment19)
y2_modelis <- lm(y2 ~ log(x1), data = experiment19)
y3_modelis <- lm(log(y3) ~ log(x1), data = experiment19)

######################################################################################################################################
#  - Raskite modelių koeficientų taškinius įverčius.
#
# • Taškinis įvertis (â, b̂) - iš imties apskaiiuotas dydis (siuo atveju koeficientai â ir b̂)
# • s_b - koeficiento standartinė paklaida.
# • b reikšmingumas: H0: b = 0 (tada, Y nepriklauso nuo X, Y = a + ε), Ha: b ≠ 0; T = b̂ / s_b turi Stjudento skirstinį su n − 2
#   laisvės laipsniais (T - per kiek sb ivertis nutoles nuo 0).
# • Interpretacija po transformacijų (kitoms sąlygoms nekintant):
#  |---------------------|-----------|-------------------------|
#  | Modelis             | X pokytis | Y vidutiniškai padidėja |
#  |---------------------|-----------|-------------------------|
#  | Y = a + b·ln(X)     | +1 %      | ≈ 0.01·b                |
#  | ln(Y) = a + b·X     | +1        | ≈ 100·b %               |
#  | ln(Y) = a + b·ln(X) | +1 %      | ≈ b %                   |
#  |---------------------|-----------|-------------------------|
######################################################################################################################################
# • summary() - modelio santrauka: koeficientų įverčiai, jų reikšmingumas, kokybės rodikliai.
######################################################################################################################################
# • Call - modelio formulė ir duomenys.
# • Residuals - liekanų Min, 1Q, Median, 3Q, Max.
# • Coefficients: eilutės (Intercept) - a, x1 arba log(x1) - b; Estimate - taškinis įvertis; Std. Error - s_b; t value - T;
#   Pr(>|t|) - p reikšmė H0: a = 0 arba b = 0.
# • Žvaigždutės (Signif. codes) - ta pati p reikšmė kaip Pr(>|t|).
# • Residual standard error ... on ... degrees of freedom - standartinė regresijos paklaida; laisvės laipsniai n − 2 (stebinių (n)
#   minus koeficientų skaičius).
# • Multiple R-squared - modelio paaiškinama Y sklaidos apie vidurkį dalis.
# • F-statistic ... on 1 and ... DF, p-value - kiek kartų modelio paaiškinta sklaida didesnė už nepaaiškintą (liekanų);
#   1 ir n − 2 - laisvės laipsniai; p < 0.05: F pakankamai didelis, modelis reikšmingas. F tikrina, ar X apskritai veikia Y,
#   t. y. H0: b = 0 (horizontali tiesė, X nieko nepaaiškina)
######################################################################################################################################
summary(y1_modelis)
summary(y2_modelis)
summary(y3_modelis)


######################################################################################################################################
#  - Raskite modelių koeficientų 0,95 pasikliautinuosius intervalus.
######################################################################################################################################
# • confint(modelis, level = 0.95) - koeficientų(a ir b) pasikliautinieji intervalai; level - pasikliovimo lygmuo.
######################################################################################################################################
# • 2.5 % - apatinė, 97.5 % - viršutinė riba (kiekvienoje pusėje lieka α/2 = 2.5 %).
######################################################################################################################################
confint(y1_modelis, level = 0.95)
confint(y2_modelis, level = 0.95)
confint(y3_modelis, level = 0.95)


######################################################################################################################################
#  - Apskaičiuokite modelių apibrėžtumo koeficientus.
#
# • R² (apibrėžtumo koeficientas) - nuo 0 iki 1 (R² = 0.95 - paaiškinta 95 % sklaidos); kuo arčiau 1, tuo taškai arčiau tiesės.
# • Vienalypėje regresijoje R² = r².
# • Ištiesintame modelyje R² - transformuoto Y (pvz., ln(y1)) sklaidos dalis, todėl modelių su skirtinga Y skale R² nelyginami.
# • Orientacinė riba R² ≥ 0.3, bet vien R² modeliui pripažinti tinkamu nepakanka.
# • Nereikšmingas b (p ≥ 0.05) - modelis netinkamas net su dideliu R².
######################################################################################################################################
# • Kiekvieno modelio R².
######################################################################################################################################
summary(y1_modelis)$r.squared
summary(y2_modelis)$r.squared
summary(y3_modelis)$r.squared



######################################################################################################################################
#  - Apskaičiuokite modelių standartines regresijos paklaidas.
#
# • se (standartinė regresijos paklaida, liekanų standartinis nuokrypis) - kiek vidutiniškai stebėtas Y nutolęs nuo tiesės
#   (modeliu nepaaiškintos sklaidos mastas).
# • se matuojama Y (ištiesintame modelyje - transformuoto Y) vienetais, todėl modelių su skirtinga Y skale se nelyginamos.
# • se ≠ Std. Error: se apibūdina viso modelio liekanas, Std. Error - vieno koeficiento įverčio tikslumas lyginant su populecijos.
######################################################################################################################################
# • sigma(modelis) - modelio se.
######################################################################################################################################
sigma(y1_modelis)
sigma(y2_modelis)
sigma(y3_modelis)



######################################################################################################################################
#  5 uzd:
#  Patikrinkite ar kievienas 3 punkte sudarytas modelis tenkina visas prielaidas. Jeigu galima pagerinti modelio kokybę,
#  parašykite ką patobulinote ir kodėl.
#
#  - Patikrinkite modelių paklaidų normalumą.
#  - Patikrinkite, ar modelių paklaidų vidurkis lygus nuliui.
#  - Patikrinkite modelių paklaidų homoskedastiškumą (dispersijų lygybę).
#  - Patikrinkite modelių paklaidų nepriklausomumą (autokoreliacijos nebuvimą).
#  - Patikrinkite, ar duomenyse yra išskirčių.
#  - Patobulinkite prielaidų netenkinantį modelį.
#  - Patikrinkite patobulinto modelio prielaidas.
######################################################################################################################################


######################################################################################################################################
#  - Patikrinkite modelių paklaidų normalumą.
#
# • Normalumo reikia t ir F testams
# • stjudentizuota liekana - liekana (taško nutolimas nuo regresijos tiesės), padalinta iš std (std tam taškui skaičiuojamas be jo,
#   nes kitaip išskirtis padidintų std ir atrodytų mažiau nutolusi), todėl visų liekanų nutolimas matuojamas vienodais vienetais
#   (std kartais).
######################################################################################################################################
# • list(y1 = y1_modelis, ...) - pavadintas modelių sąrašas; names() - jo pavadinimai ("y1", "y2", "y3").
# • hist(): breaks = 10 - apytikslis stulpelių skaičius; freq = FALSE - vertikalioje ašyje tankis (numatytai - dažniai).
# • qqPlot(modelis) - stjudentizuotų liekanų Q-Q grafikas su pasikliautinąja juosta.
######################################################################################################################################
# • Histogramoje aukštesnis stulpelis - daugiau liekanų tame intervale.
# • qqPlot:
#     ◦ t Quantiles (horizontali ašis) - Stjudento skirstinio kvantiliai;
#     ◦ Studentized Residuals (vertikali ašis) - stjudentizuotos liekanos;
#     ◦ tiesė - kur būtų taškai esant normalumui; punktyrinė 95 % juosta - taškai jos viduje dera su normalumu;
#     ◦ skaičiai - dviejų labiausiai nuo tiesės nutolusių stebinių eilės numeriai.
######################################################################################################################################

library(car)

experiment19_modeliai <- list(y1 = y1_modelis, y2 = y2_modelis, y3 = y3_modelis)

par(mfrow = c(3, 2))

for (y in names(experiment19_modeliai)) 
{
  experiment19_liekanos <- residuals(experiment19_modeliai[[y]])
  
  hist(experiment19_liekanos, breaks = 10, freq = FALSE, main = paste(y, "modelio liekanu histograma"), xlab = "Liekanos")
  qqPlot(experiment19_modeliai[[y]], main = paste(y, "modelio liekanu QQ grafikas"))
  
  cat("\nY =", y, "\n")
  print(shapiro.test(experiment19_liekanos))
}



######################################################################################################################################
#  - Patikrinkite, ar modelių paklaidų vidurkis lygus nuliui.
#
# • Nulinis paklaidų vidurkis - modelis sistemingai nepervertina ir nenuvertina Y.
# • Liekanų prieš prognozes grafike taškai turi svyruoti apie 0 be kreivumo; ryškus kreivumas - netinkama modelio forma.
######################################################################################################################################
# • plot(modelis, which = ...) - diagnostinis grafikas: 1 - liekanos prieš prognozes, 2 - Q-Q, 3 - Scale-Location, 4 - Cooko atstumai.
######################################################################################################################################
# • t.test: t - kiek liekanų vidurkis nutolęs nuo 0.
# • Residuals vs Fitted: Fitted values - prognozės; raudona linija - liekanų vidurkis; skaičiai - 3 labiausiai
#   nutolusių stebinių numeriai.
######################################################################################################################################
par(mfrow = c(1, 3))

for (y in names(experiment19_modeliai)) 
{
  plot(experiment19_modeliai[[y]], which = 1, main = y)
  
  cat("\nY =", y, "\n")
  print(t.test(residuals(experiment19_modeliai[[y]])))
}



######################################################################################################################################
#  - Patikrinkite modelių paklaidų homoskedastiškumą (dispersijų lygybę).
#
# • Homoskedastiškumas - prie visų X paklaidų dispersija vienoda; priešingai - heteroskedastiškumas.
# • Breusch–Pagan (BP): H0 - dispersija pastovi (prielaida tenkinama), Ha - nepastovi.
# • Grafike liekanų sklaidos plotis turi būti panašus visame prognozių intervale; platėjantis ar siaurėjantis „piltuvas“ -
#   heteroskedastiškumas.
######################################################################################################################################
# • bptest: BP - kiek liekanų sklaida priklauso nuo regresoriaus (nepriklausomas kintamasis x1).
# • Scale-Location: √|Standardized residuals| - šaknis iš standartizuotos liekanos (liekana / standartinis nuokrypis, std su tuo tasku)
#   modulio, t. y. sklaidos dydis; raudona linija - vidurkis.
######################################################################################################################################
library(lmtest)

par(mfrow = c(1, 3))

for (y in names(experiment19_modeliai))
{
  plot(experiment19_modeliai[[y]], which = 3, main = y)
  
  cat("\nY =", y, "\n")
  print(bptest(experiment19_modeliai[[y]]))
}



######################################################################################################################################
#  - Patikrinkite modelių paklaidų nepriklausomumą (autokoreliacijos nebuvimą).
#
# • Autokoreliacija - gretimų (pagal surinkimo eilę) stebinių paklaidos susijusios (is vienos paklaidos galima nuspesti kita: jos dydi
#   ar zenkla); jos nebuvimas - nepriklausomumas.
# • Durbin–Watson tikrina tik pirmos eilės autokoreliaciją: H0 - jos nėra (prielaida tenkinama), Ha - yra.
# • Liekanų pagal eilę grafike: ženklai kaitaliojasi atsitiktinai - nepriklausomos; ilgos vienodo ženklo sekos - teigiama (yra geras
#   sansas, kad kita paklaida bus to pacio zenklo), nuolatinis kaitaliojimasis (+ - + -) - neigiama autokoreliacija (yra geras sansas,
#   kad kita paklaida bus priesingo zenklo)
# • Netinkama modelio forma taip pat pasireiškia kaip autokoreliacija.
######################################################################################################################################
# • dwtest(modelis, alternative = "two.sided") - Durbin–Watson testas; "two.sided" - tikrinama ir teigiama, ir neigiama.
# • plot(..., type = "b") - taškai, sujungti linijomis; abline(h = 0) - horizontali linija per 0.
######################################################################################################################################
# • dwtest: DW nuo 0 iki 4; ≈ 2 - autokoreliacijos nėra, link 0 - teigiama, link 4 - neigiama.
# • Liekanų grafike horizontali ašis - stebinio eilės numeris (duomenys surikiuoti pagal x1 didėjančiai).
######################################################################################################################################
par(mfrow = c(1, 3))

for (y in names(experiment19_modeliai))
{
  plot(residuals(experiment19_modeliai[[y]]), type = "b", main = y,
       xlab = "Stebinio eile", ylab = "Liekanos")
  abline(h = 0, col = "red")
  
  cat("\nY =", y, "\n")
  print(dwtest(experiment19_modeliai[[y]], alternative = "two.sided"))
}



######################################################################################################################################
#  - Patikrinkite, ar duomenyse yra išskirčių.
#
# • rstudent (stjudentizuota liekana): |rstudent| > 2 - galima išskirtis, > 3 - išskirtis.
# • Tikrinant visus stebinius kartu, p koreguojamos Bonferroni pataisa (kitaip kuris nors atrodytų reikšmingas atsitiktinai):
#   Bonferroni p < 0.05 - reikšminga išskirtis, ≥ 0.05 - reikšmingų išskirčių nėra.
# • Išskirtis šalinama tik patvirtinus matavimo ar įvedimo klaidą, kai stebinys iš kitos populiacijos ar prieštarauja tyrimo
#   logikai.
# • Pašalinus išskirtį, modelis sudaromas iš naujo ir lyginama:
#     ◦ a ir b - jei stipriai pasikeitė, išskirtis buvo įtakinga („traukė“ tiesę);
#     ◦ R² ir se - ar modelis tiksliau aprašo duomenis;
#     ◦ prielaidos - ar tapo tenkinamos.
######################################################################################################################################
# • outlierTest(modelis) - didžiausio |rstudent| stebinių reikšmingumas su Bonferroni pataisa.
######################################################################################################################################
# • No Studentized residuals with Bonferroni p < 0.05 - reikšmingų išskirčių nėra, žemiau (Largest |rstudent|) - tik labiausiai
#   nutolęs stebinys; be šios eilutės išvardyti stebiniai - reikšmingos išskirtys.
# • rstudent: didesnis modulis - stebinys labiau nutolęs; + - stebėta reikšmė didesnė už prognozę, − - mažesnė.
# • unadjusted p-value - nekoreguota (vieno stebinio) p reikšmė.
# • Bonferroni p: NA - koreguota reikšmė > 1 (išskirties tikrai nėra).
######################################################################################################################################
for (y in names(experiment19_modeliai))
{
  cat("\nY =", y, "\n")
  print(outlierTest(experiment19_modeliai[[y]]))
}



######################################################################################################################################
#  - Patobulinkite prielaidų netenkinantį modelį.
#
# • Netenkinant prielaidų, p reikšmės ir pasikliautinieji intervalai nepatikimi.
# • Heteroskedastiškumas: Y transformacijos (√Y, ln(Y), 1/Y), jei nepadeda - White (heteroskedastiškumui atsparios)
#   standartinės paklaidos.
# • White pataisa nekeičia koeficientų įverčių, tik jų std, t, p ir pasikliautinuosius intervalus, kad jie
#   būtų patikimi esant nevienodoms dispersijoms.
# • Nenormalumas, kurio transformacijos nepataiso - kvantilinė regresija.
######################################################################################################################################
# • experiment19[-3, ] - lentelė be 3 eilutės (išskirties).
# • coef(modelis) - koeficientų įverčiai.
# • vcovHC(modelis, type = "HC3") - White koeficientų kovariacijų matrica; HC3 - rekomenduojamas variantas.
# • coeftest(modelis, vcov = ...) - koeficientų t testai su nurodytomis (White) paklaidomis; coefci() - pasikliautinieji intervalai.
######################################################################################################################################
# • Pirmas stulpelis (be pavadinimo) - stebinio eilės numeris.
# • t test of coefficients ir coefci() - kaip summary() koeficientų lentelė ir confint(), tik su White paklaidomis.
######################################################################################################################################
experiment19_be3 <- experiment19[-3, ]
y1_modelis2 <- lm(log(y1) ~ x1, data = experiment19_be3)

coef(y1_modelis)
coef(y1_modelis2)

summary(y1_modelis)$r.squared
summary(y1_modelis2)$r.squared

sigma(y1_modelis)
sigma(y1_modelis2)

library(sandwich)

coeftest(y1_modelis2, vcov = vcovHC(y1_modelis2, type = "HC3"))
coefci(y1_modelis2, vcov = vcovHC(y1_modelis2, type = "HC3"))




######################################################################################################################################
#  - Patikrinkite patobulinto modelio prielaidas.
######################################################################################################################################
# • qqPlot ir outlierTest rodo pradinius eilučių numerius (be 3), liekanų pagal eilę grafikas - 1–19.
######################################################################################################################################
y1_modelis2_liekanos <- residuals(y1_modelis2)

par(mfrow = c(2, 3))

hist(y1_modelis2_liekanos, breaks = 10, freq = FALSE,
     main = "y1 (be isskirties (3 eil))\n liekanu histograma", xlab = "Liekanos")
qqPlot(y1_modelis2, main = "y1 (be isskirties (3 eil)) liekanu QQ grafikas")
plot(y1_modelis2, which = 1, main = "y1 (be isskirties (3 eil))")
plot(y1_modelis2, which = 3, main = "y1 (be isskirties (3 eil))")
plot(y1_modelis2_liekanos, type = "b", main = "y1 (be isskirties (3 eil))",
     xlab = "Stebinio eile", ylab = "Liekanos")
abline(h = 0, col = "red")

shapiro.test(y1_modelis2_liekanos)
t.test(y1_modelis2_liekanos)
bptest(y1_modelis2)
dwtest(y1_modelis2, alternative = "two.sided")
outlierTest(y1_modelis2)




######################################################################################################################################
#  6 uzd:
#  Apskaičiuokite ir nubraižykite Y sąlyginio vidurkio ir Y reikšmių prognozavimo pasikliautinąsias juostas kiekvienam galutiniam
#  (jei buvo patobulintas) 3 punkte sudarytam modeliui.
#
#  - Apskaičiuokite kiekvieno galutinio modelio Y sąlyginio vidurkio pasikliautinąsias juostas.
#  - Apskaičiuokite kiekvieno galutinio modelio Y reikšmių prognozavimo pasikliautinąsias juostas.
#  - Nubraižykite kiekvieno galutinio modelio sąlyginio vidurkio ir prognozavimo pasikliautinąsias juostas.
######################################################################################################################################



######################################################################################################################################
#  - Apskaičiuokite kiekvieno galutinio modelio Y sąlyginio vidurkio pasikliautinąsias juostas.
#
# • Pasikliautinoji juosta - kiekvienai X reikšmei apskaičiuojamas sąlyginio vidurkio pasikliautinasis intervalas; visos apatinės
#   ribos sujungiamos į vieną liniją, viršutinės - į kitą, o tarp jų gaunama juosta.
# • 95 % galioja kiekvienai X reikšmei atskirai, ne visai juostai kartu.
# • y1 ir y3 juostos - ln skalėje (ln(y1), ln(y3)), nes taip sudaryti modeliai.
######################################################################################################################################
# • seq(nuo, iki, length.out = 100) - 100 tolygiai išdėstytų reikšmių.
# • data.frame(x1 = ...) - lentelė su stulpeliu x1 (vardas turi sutapti su modelio kintamuoju, kad predict() jį rastų).
# • predict(modelis, newdata = ..., interval = "confidence", level = 0.95) - prognozės naujoms X reikšmėms (newdata);
#   "confidence" - su sąlyginio vidurkio pasikliautinuoju intervalu.
######################################################################################################################################
# • Eilutės - sekos x1 reikšmės (head() - pirmosios 6).
# • fit - prognozė (sąlyginio vidurkio įvertis); lwr, upr - jo pasikliautinojo intervalo ribos.
######################################################################################################################################
experiment19_x1Seka <- data.frame(x1 = seq(min(experiment19$x1), max(experiment19$x1), length.out = 100))

y1_vidurkioJuosta <- predict(y1_modelis2, newdata = experiment19_x1Seka, interval = "confidence", level = 0.95)
y2_vidurkioJuosta <- predict(y2_modelis, newdata = experiment19_x1Seka, interval = "confidence", level = 0.95)
y3_vidurkioJuosta <- predict(y3_modelis, newdata = experiment19_x1Seka, interval = "confidence", level = 0.95)

head(y1_vidurkioJuosta)
head(y2_vidurkioJuosta)
head(y3_vidurkioJuosta)


######################################################################################################################################
#  - Apskaičiuokite kiekvieno galutinio modelio Y reikšmių prognozavimo pasikliautinąsias juostas.
#
# • Prognozavimo intervalas - vieno naujo stebėjimo Y reikšmei, ne vidurkiui.
# • Jis visada (net didelėje imtyje) platesnis už vidurkio intervalą: apima vidurkio įvertinimo neapibrėžtumą ir naujo
#   stebėjimo nuokrypį nuo vidurkio.
# • 95 % - kartojant daug kartų, apie 95 % taip sudarytų intervalų apimtų naują stebėjimą.
######################################################################################################################################
# • interval = "prediction" - prognozavimo intervalas.
######################################################################################################################################
# • fit - kaip vidurkio juostoje; lwr, upr - prognozavimo intervalo ribos.
######################################################################################################################################
y1_prognozesJuosta <- predict(y1_modelis2, newdata = experiment19_x1Seka, interval = "prediction", level = 0.95)
y2_prognozesJuosta <- predict(y2_modelis, newdata = experiment19_x1Seka, interval = "prediction", level = 0.95)
y3_prognozesJuosta <- predict(y3_modelis, newdata = experiment19_x1Seka, interval = "prediction", level = 0.95)

head(y1_prognozesJuosta)
head(y2_prognozesJuosta)
head(y3_prognozesJuosta)



######################################################################################################################################
#  - Nubraižykite kiekvieno galutinio modelio sąlyginio vidurkio ir prognozavimo pasikliautinąsias juostas.
######################################################################################################################################
# • vardas <- function(argumentai) { ... } - metodas
# • vidurkioJuosta[, "fit"] - stulpelis pagal pavadinimą.
# • library(ggplot2) - įkelia paketą ggplot2.
# • ggplot() - pradeda grafiką, sluoksniai pridedami „+“:
#     ◦ aes() - kintamieji ašims ir spalvai;
#     ◦ geom_ribbon() - juosta tarp ymin ir ymax; fill - spalvos grupė; alpha = 0.35 - permatomumas;
#     ◦ geom_line() - linija (linewidth - storis); geom_point() - taškai (color - spalva, size - dydis);
#     ◦ scale_fill_manual(values, name) - juostų spalvos ir legendos pavadinimas;
#     ◦ labs() - antraštė ir ašių pavadinimai; theme_bw() - baltas fonas.
######################################################################################################################################
# • Juoda linija - modelis: pagal ją prognozuojama ln(y1) reikšmė duotam x1.
# • Raudoni taškai - stebėjimai, iš kurių sudarytas modelis.
# • Violetinė juosta - sąlyginio vidurkio 95 % pasikliautinasis intervalas: su 95 % tikimybe tikrasis ln(y1) vidurkis prie to x1
#   yra joje.
# • Geltona juosta - 95 % prognozavimo intervalas: su 95 % tikimybe joje pateks naujas stebėjimas prie to x1.
######################################################################################################################################
library(ggplot2)

experiment19_juostuGrafikas <- function(vidurkioJuosta, prognozesJuosta, x, y, yPavadinimas)
{
  juostos <- data.frame(x1 = experiment19_x1Seka$x1,
                        fit = vidurkioJuosta[, "fit"],
                        vidurkioLwr = vidurkioJuosta[, "lwr"],
                        vidurkioUpr = vidurkioJuosta[, "upr"],
                        prognozesLwr = prognozesJuosta[, "lwr"],
                        prognozesUpr = prognozesJuosta[, "upr"])
  taskai <- data.frame(x1 = x, y = y)
  
  ggplot() +
    geom_ribbon(data = juostos, aes(x = x1, ymin = prognozesLwr, ymax = prognozesUpr, fill = "Prognozavimo"), alpha = 0.35) +
    geom_ribbon(data = juostos, aes(x = x1, ymin = vidurkioLwr, ymax = vidurkioUpr, fill = "Salyginio vidurkio"), alpha = 0.35) +
    geom_line(data = juostos, aes(x = x1, y = fit), linewidth = 1.1) +
    geom_point(data = taskai, aes(x = x1, y = y), color = "red", size = 1.8) +
    scale_fill_manual(values = c("Prognozavimo" = "orange", "Salyginio vidurkio" = "blue"), name = "95 % juostos") +
    labs(title = paste(yPavadinimas, "pasikliautinosios juostos"), x = "x1", y = yPavadinimas) +
    theme_bw()
}

experiment19_juostuGrafikas(y1_vidurkioJuosta, y1_prognozesJuosta, experiment19_be3$x1, log(experiment19_be3$y1), "ln(y1)")
experiment19_juostuGrafikas(y2_vidurkioJuosta, y2_prognozesJuosta, experiment19$x1, experiment19$y2, "y2")
experiment19_juostuGrafikas(y3_vidurkioJuosta, y3_prognozesJuosta, experiment19$x1, log(experiment19$y3), "ln(y3)")




######################################################################################################################################
#  7 uzd:
#  Pagal gautus rezultatus, vienai pasirinktai regresijos funkcijai (Y1, Y2 arba Y3) pateikite: regresijos analizinę išraišką,
#  išvadas apie regresijos lygties koeficientus ir jų pasikliautinuosius intervalus, dvi išvadas apie priklausomo kintamojo
#  sąlyginio vidurkio ir prognozės reikšmes populiacijoje prie dviejų laisvai pasirinktų nepriklausomo kintamojo reikšmių.
#
#  - Pateikite pasirinkto y2 modelio koeficientų taškinius įverčius ir 0,95 pasikliautinuosius intervalus.
#  - Apskaičiuokite y2 sąlyginio vidurkio 0,95 pasikliautinuosius intervalus dviejose pasirinktose x1 reikšmėse.
#  - Apskaičiuokite y2 reikšmių 0,95 prognozavimo intervalus tose pačiose x1 reikšmėse.
######################################################################################################################################


######################################################################################################################################
#  - Pateikite pasirinkto y2 modelio koeficientų taškinius įverčius ir 0,95 pasikliautinuosius intervalus.
######################################################################################################################################
coef(y2_modelis)
confint(y2_modelis, level = 0.95)


######################################################################################################################################
#  - Apskaičiuokite y2 sąlyginio vidurkio 0,95 pasikliautinuosius intervalus dviejose pasirinktose x1 reikšmėse.
######################################################################################################################################
experiment19_xp <- data.frame(x1 = c(40, 60))

y2_vidurkioPI <- predict(y2_modelis, newdata = experiment19_xp, interval = "confidence", level = 0.95)
round(y2_vidurkioPI, 2)



######################################################################################################################################
#  - Apskaičiuokite y2 reikšmių 0,95 prognozavimo intervalus tose pačiose x1 reikšmėse.
######################################################################################################################################
y2_prognozesPI <- predict(y2_modelis, newdata = experiment19_xp, interval = "prediction", level = 0.95)
round(y2_prognozesPI, 2)




######################################################################################################################################
#  8 uzd:
#  Duotas duomenų failas economics.sas7bdat. Iš failo ištrinkite eilutes nuo N * 10 iki N * 50 imtinai, čia N - jūsų varianto
#  numeris). Sudarykite geriausią regresijos modelį, kai priklausomas kintamasis yra Y, o nepriklausomi kintamieji - X1, X2, X3,
#  X4, X5 ir C1.
#  |------------|-------------------------------|----------------------------------------------------|
#  | Kintamasis | Pavadinimas                   | Aprašymas                                          |
#  |------------|-------------------------------|----------------------------------------------------|
#  | Obs        | Observation ID                | Įrašo numeris                                      |
#  | x1         | GDP per capita (thousand USD) | Vienam gyventojui tenkantis BVP                    |
#  | x2         | Investment Rate (%)           | Bendrojo pagrindinio kapitalo formavimas, % BVP    |
#  | x3         | Employment Rate (%)           | Užimtųjų dalis darbingo amžiaus populiacijoje      |
#  | x4         | Inflation Rate (%)            | Metinis vartotojų kainų augimas                    |
#  | x5         | Trade Balance (% of GDP)      | Eksporto ir importo skirtumas, gali būti neigiamas |
#  | NR         | Number                        | Skaitinis identifikatorius                         |
#  | c1         | Region Type                   | 0 = besivystantis, 1 = išsivystęs                  |
#  | c2         | Economic Sector               | 1 = žemės ūkis, 2 = pramonė, 3 = paslaugos         |
#  | y          | Economic Growth Rate (%)      | Priklausomasis kintamasis – metinis BVP augimas    |
#  |------------|-------------------------------|----------------------------------------------------|
#  Sudarykite geriausią tiesinės regresijos modelį. Tam atlikite žemiau išdėstytus punktus.
#  (a) Kaip atrinkote reikšmingus modelio kintamuosius?
#  (b) Ar modelyje yra multikolinearumo problema? Jei yra patobulinkite modelį, kad nebūtų tarpusavyje stipriai koreliuojančių
#      nepriklausomų kintamųjų.
#  (c) Jei yra grubių išskirčių, jas pašalinkite.
#  (d) Ar modelis tenkina visas prielaidas? Jei netenkina, ką galima pataisyti?
#  (e) Ar gautas modelis tinka duomenims? Pakomentuokite modelio kokybės rodiklius.
#  (f) Parašykite bent dvi išvadas iš gautojo modelio koeficientų ir pasikliautinųjų intervalų imčiai ir populiacijai.
#  (g) Laisvai pasirinkus nepriklausomų kintamųjų reikšmes, parašykite vieną išvadą priklausomo kintamojo reikšmei.
#
#  - Importuokite duomenų failą economics.sas7bdat.
#  - Ištrinkite eilutes nuo 190 (19 * 10) iki 950 (19 * 50) imtinai.
#  - Sudarykite pilną tiesinės regresijos modelį su visais nepriklausomais kintamaisiais x1, x2, x3, x4, x5 ir c1.
#  - Atrinkite reikšmingus modelio kintamuosius.
#  - Patikrinkite, ar modelyje yra multikolinearumo problema.
#  - Suraskite grubias išskirtis.
#  - Pašalinkite grubias išskirtis ir sudarykite modelį be jų.
#  - Patikrinkite modelio paklaidų normalumą.
#  - Patikrinkite, ar modelio paklaidų vidurkis lygus nuliui.
#  - Patikrinkite, ar tinkamai parinkta modelio forma (Ramsey RESET testas).
#  - Patikrinkite modelio paklaidų homoskedastiškumą (dispersijų lygybę).
#  - Patikrinkite modelio paklaidų nepriklausomumą (autokoreliacijos nebuvimą).
#  - Suraskite įtakingus stebinius pagal Cooko atstumą.
#  - Suraskite įtakingus stebinius pagal centruotą stebinio svertą.
#  - Suraskite įtakingus stebinius pagal DfFits reikšmes.
#  - Suraskite įtakingus stebinius pagal DfBetas reikšmes.
#  - Patobulinkite prielaidų netenkinantį modelį.
#  - Patikrinkite patobulinto modelio prielaidas.
#  - Apskaičiuokite modelio kokybės rodiklius.
#  - Apskaičiuokite modelio koeficientų taškinius įverčius ir 95 % pasikliautinuosius intervalus.
#  - Laisvai pasirinktoms nepriklausomų kintamųjų reikšmėms apskaičiuokite y prognozę ir jos 95 % prognozavimo intervalą.
######################################################################################################################################




######################################################################################################################################
#  - Importuokite duomenų failą economics.sas7bdat.
######################################################################################################################################
# • haven - SAS, SPSS ir Stata failų nuskaitymo paketas; read_sas() - nuskaito .sas7bdat failą.
# • as.data.frame() - tibble → data.frame, kurio eilučių numeriai išlieka pašalinus eilutes (išskirtys bus rodomos pradiniais
#   numeriais).
######################################################################################################################################
# • Obs stulpelio nėra - įrašo numeris yra NR (1, 2, 3, ...).
# • c1 ir c2 užkoduoti skaičiais, todėl rodomi kaip num.
######################################################################################################################################
library(haven)

economics <- as.data.frame(read_sas("economics.sas7bdat"))
str(economics)
head(economics)




######################################################################################################################################
#  - Ištrinkite eilutes nuo 190 (19 * 10) iki 950 (19 * 50) imtinai.
######################################################################################################################################
# • -(190:950) - skliaustai būtini: -190:950 būtų seka nuo -190 iki 950.
# • nrow() - eilučių skaičius.
######################################################################################################################################
# • nrow(): 1500 - 761 = 739 eilutės.
# • economics19[188:191, ] - po 189 eina 951, t. y. 190–950 pašalintos imtinai.
######################################################################################################################################
economics19 <- economics[-(190:950), ]
nrow(economics19)
economics19[188:191, ]




######################################################################################################################################
#  - Sudarykite pilną tiesinės regresijos modelį su visais nepriklausomais kintamaisiais x1, x2, x3, x4, x5 ir c1.
#
# • Daugialypė regresija - Y ryšys su keliais regresoriais X1, ..., Xk.
# • βj - Xj koeficientas
# • c1 - pseudokintamasis (kategorinis: 0 ir 1). Jo koeficientas apskaičiuojamas kaip c1 = 1 ir c1 = 0 grupių Y vidurkių
#   skirtumas, atėmus kitų x įtaką; parodo, kiek c1 = 1 grupės Y vidutiniškai didesnis (ar mažesnis) esant vienodiems kitiems x.
#   Grupių lygtys lygiagrečios (x įtaka Y abiejose grupėse vienoda, tiesės tik pastumtos viena nuo kitos per c1 koeficientą) -
#   skiriasi tik laisvasis narys.
# • Bendrasis F testas: H0 - visi koeficientai prie regresorių lygūs 0, Ha - bent vienas ne; atmetus H0 nežinoma, kuris.
# • Koeficiento t testas - ar regresorius reikšmingai susijęs su Y, atsižvelgus į kitus regresorius.
######################################################################################################################################
# • lm(y ~ x1 + x2 + ...) - „+“ prideda regresorių.
######################################################################################################################################
economics19_pilnasModelis <- lm(y ~ x1 + x2 + x3 + x4 + x5 + c1, data = economics19)
summary(economics19_pilnasModelis)




######################################################################################################################################
#  - Atrinkite reikšmingus modelio kintamuosius.
#
# • Nereikšmingi regresoriai šalinami po vieną (pirmiausia su didžiausia p, nes jo ryšys su Y silpniausiai pagrįstas), nes
#   pašalinus vieną kitų įverčiai ir p pasikeičia; kartojama, kol visi likę reikšmingi.
######################################################################################################################################
economics19_modelisBeX5 <- lm(y ~ x1 + x2 + x3 + x4 + c1, data = economics19)
summary(economics19_modelisBeX5)

economics19_modelis <- lm(y ~ x1 + x2 + x3 + c1, data = economics19)
summary(economics19_modelis)



######################################################################################################################################
#  - Patikrinkite, ar modelyje yra multikolinearumo problema.
#
# • Multikolinearumas - stiprus tiesinis ryšys tarp regresorių; didina koeficientų paklaidas, mažina stabilumą (tikslus - kai
#   regresorius yra tikslus kitų tiesinis derinys).
# • VIF (dispersijos didėjimo daugiklis) - kiek regresorius tiesiškai susijęs su kitais (kiek kiti regresoriai  paaiskina matuojama 
#   regresoriu):
#  |--------------|-------------------|
#  | VIF          | Multikolinearumas |
#  |--------------|-------------------|
#  | < 4          | Nėra problemos    |
#  | 4 < VIF < 10 | Vidutinis         |
#  | ≥ 10         | Stiprus           |
#  |--------------|-------------------|
# • Dažna riba VIF > 5 - praktinė gairė, ne testas (p reikšmės nėra).
######################################################################################################################################
# • economics19[, c("x1", "x2", ...)] - nurodyti stulpeliai (visos eilutės).
# • vif(modelis) - kiekvieno regresoriaus VIF.
######################################################################################################################################
# • vif(): 1 - jokio tiesinio ryšio su kitais regresoriais.
######################################################################################################################################
library(car)

round(cor(economics19[, c("x1", "x2", "x3", "x4", "x5", "c1")]), 3)
vif(economics19_pilnasModelis)
vif(economics19_modelis)




######################################################################################################################################
#  - Suraskite grubias išskirtis.
#
######################################################################################################################################
# • rstudent(modelis) - stebinių stjudentizuotos liekanos
# • which(sąlyga) - elementų, kuriems sąlyga teisinga, numeriai;
######################################################################################################################################
# • which(): viršuje - eilučių vardai, apačioje - vieta lentelėje economics19.
# • summary(economics19$y) - y aprašomoji statistika, su kuria lyginamos išskirčių y reikšmės.
######################################################################################################################################
economics19_rstudent <- rstudent(economics19_modelis)
which(abs(economics19_rstudent) > 3)
outlierTest(economics19_modelis)

summary(economics19$y)
economics19[abs(economics19_rstudent) > 3, ]




######################################################################################################################################
#  - Pašalinkite grubias išskirtis ir sudarykite modelį be jų.
######################################################################################################################################
# • cbind() - sujungia vektorius kaip lentelės stulpelius.
######################################################################################################################################
# • summary(economics19_pilnasModelis2) - pilnas modelis be išskirčių: ar nepasikeitė kintamųjų atranka.
# • suIsskirtimis, beIsskirciu - koeficientai modelyje su išskirtimis ir be jų.
######################################################################################################################################
economics19_beIsskirciu <- economics19[-which(abs(economics19_rstudent) > 3), ]
nrow(economics19_beIsskirciu)

economics19_pilnasModelis2 <- lm(y ~ x1 + x2 + x3 + x4 + x5 + c1, data = economics19_beIsskirciu)
summary(economics19_pilnasModelis2)

economics19_modelis2 <- lm(y ~ x1 + x2 + x3 + c1, data = economics19_beIsskirciu)
summary(economics19_modelis2)

round(cbind(suIsskirtimis = coef(economics19_modelis), beIsskirciu = coef(economics19_modelis2)), 3)




######################################################################################################################################
#  - Patikrinkite modelio paklaidų normalumą.
######################################################################################################################################
economics19_liekanos <- residuals(economics19_modelis2)

par(mfrow = c(1, 2))
hist(economics19_liekanos, breaks = 30, freq = FALSE, main = "Modelio liekanu histograma", xlab = "Liekanos")
qqPlot(economics19_modelis2, main = "Modelio liekanu QQ grafikas")

shapiro.test(economics19_liekanos)




######################################################################################################################################
#  - Patikrinkite, ar modelio paklaidų vidurkis lygus nuliui.
######################################################################################################################################
par(mfrow = c(1, 1))
plot(economics19_modelis2, which = 1)

t.test(economics19_liekanos)




######################################################################################################################################
#  - Patikrinkite, ar tinkamai parinkta modelio forma (Ramsey RESET testas).
#
# • RESET - ar prognozių kvadratas ir kubas (ŷ² ir ŷ³ - modelio prognozės (paskaiciuojamos is regresoriu: y = b+a1x1+a2x2+...), 
#   pakeltos kvadratu ir kubu ir pridėtos kaip nauji regresoriai) reikšmingai pagerina modelį, t. y. ar liko neaprašytų netiesinių 
#   priklausomybių: H0 - nereikia (esama forma tinkama), Ha - bent vienas reikšmingas (esama forma nepakankama).
# • Jie apima regresorių kvadratų ir sąveikų derinius, bet testas nepasako, kurio nario trūksta.
######################################################################################################################################
# • resettest(modelis, power = 2:3, type = "fitted") - RESET testas; power = 2:3 - kvadratas ir kubas, type = "fitted" - prognozių.
######################################################################################################################################
# • RESET (≥ 0) - kuo didesnė, tuo labiau kvadratas ir kubas pagerina modelį.
# • df1 - papildomų narių skaičius, df2 - pagalbinio modelio liekanų laisvės laipsniai.
######################################################################################################################################
library(lmtest)

resettest(economics19_modelis2, power = 2:3, type = "fitted")




######################################################################################################################################
#  - Patikrinkite modelio paklaidų homoskedastiškumą (dispersijų lygybę).
#
# • White'o testas - išsamesnis už Breusch–Pagan, hipotezės tos pačios.
######################################################################################################################################
# • skedastic::white(modelis, interactions = TRUE) - White'o testas; interactions = TRUE - tikrinamos ir regresorių sandaugos.
######################################################################################################################################
# • white(): statistic - kaip BP, p.value - p reikšmė, parameter - laisvės laipsniai.
######################################################################################################################################
plot(economics19_modelis2, which = 3)

bptest(economics19_modelis2)
skedastic::white(economics19_modelis2, interactions = TRUE)




######################################################################################################################################
#  - Patikrinkite modelio paklaidų nepriklausomumą (autokoreliacijos nebuvimą).
######################################################################################################################################
# • Liekanų grafike horizontali ašis - eilė lentelėje (pagal NR, t. y. surinkimo eilę).
######################################################################################################################################
plot(economics19_liekanos, type = "b", main = "Liekanos pagal stebiniu eile", xlab = "Stebinio eile", ylab = "Liekanos")
abline(h = 0, col = "red")

dwtest(economics19_modelis2, alternative = "two.sided")




######################################################################################################################################
#  - Suraskite įtakingus stebinius pagal Cooko atstumą.
#
# • Įtakingas stebinys - jį pašalinus pastebimai keičiasi koeficientai ar prognozės; nebūtinai išskirtis.
# • Cooko atstumas (Di) - kiek pasikeičia visos prognozės, pašalinus i-ąjį stebinį.
# • Riba Di > 4/n - galimai įtakingas
######################################################################################################################################
# • cooks.distance(modelis) - stebinių Cooko atstumai;
# • nobs() - grąžina stebėjimų skaičių, kuris realiai buvo panaudotas įvertinant modelį
# • sum(sąlyga) - kiek elementų tenkina sąlygą.
# • plot(..., type = "h") - vertikalūs brūkšniai nuo 0; abline(..., lty = 2) - punktyrinė linija.
######################################################################################################################################
# • Grafike horizontali ašis - vieta lentelėje; raudona punktyrinė linija - riba 4/n.
######################################################################################################################################
economics19_cook <- cooks.distance(economics19_modelis2)
economics19_cookRiba <- 4 / nobs(economics19_modelis2)

which(economics19_cook > economics19_cookRiba)
sum(economics19_cook > economics19_cookRiba)

plot(economics19_cook, type = "h", ylab = "Cook's distance", main = "Cook's distance")
abline(h = economics19_cookRiba, col = "red", lty = 2)




######################################################################################################################################
#  - Suraskite įtakingus stebinius pagal centruotą stebinio svertą.
#
# • Svertas - kiek neįprastos stebinio X reikšmės, palyginti su kitais; didesnis - daugiau galimybių paveikti modelį
# • Centruotas svertas - X reikšmių derinio nutolimas nuo vidurkių, įvertinant sklaidą ir tarpusavio ryšius.
# • Riba: centruotas svertas > (2(K + 1) - 1) / n (griežčiau - 3 vietoj 2).
######################################################################################################################################
# • hatvalues(modelis) - svertai; atėmus 1/n - centruoti.
# • length(coef(modelis)) - 1: regresoriu skaicius (K) (length() - elementų skaičius, atimamas laisvasis narys).
######################################################################################################################################
economics19_n <- nobs(economics19_modelis2)
economics19_K <- length(coef(economics19_modelis2)) - 1

economics19_svertas <- hatvalues(economics19_modelis2) - 1 / economics19_n
economics19_svertoRiba <- (2 * (economics19_K + 1) - 1) / economics19_n

which(economics19_svertas > economics19_svertoRiba)

plot(economics19_svertas, type = "h", ylab = "Centruotas svertas", main = "Centruotas stebinio svertas")
abline(h = economics19_svertoRiba, col = "red", lty = 2)




######################################################################################################################################
#  - Suraskite įtakingus stebinius pagal DfFits reikšmes.
#
# • DfFits - kiek i-ojo stebinio pašalinimas pakeičia jo paties prognozę (standartizuota).
# • Riba: |DfFits| > 2·√((K + 1) / n) - stebinys reikšmingai veikia prognozę (K - regresoriu sk)
######################################################################################################################################
# • dffits(modelis) - DfFits reikšmės
# • ifelse(sąlyga, "red", "steelblue") - "red", kai sąlyga teisinga, kitaip "steelblue".
# • ylim - vertikalios ašies ribos; expression(Std.DfFit[i]) - pavadinimas su apatiniu indeksu.
# • text(x, y, labels, pos = 3) - tekstas virš taško (cex - dydis).
# • legend("topright", legend, lty, col, lwd) - legenda dešinėje viršuje: užrašai, linijų tipai, spalvos, storiai.
######################################################################################################################################
# • Lentelė - ribą viršijantys stebiniai (stebejimas - pradinis eilutės numeris).
# • Grafike raudoni brūkšniai - viršijantys ribą (punktyrinės linijos ± riba), skaičiai - jų numeriai.
######################################################################################################################################
economics19_dffits <- dffits(economics19_modelis2)
economics19_dffitsRiba <- 2 * sqrt((economics19_K + 1) / economics19_n)
economics19_dffitsItakingi <- which(abs(economics19_dffits) > economics19_dffitsRiba)

economics19_dffitsRezultatai <- data.frame(
  stebejimas = names(economics19_dffits),
  DfFits     = round(economics19_dffits, 4),
  itakingas  = abs(economics19_dffits) > economics19_dffitsRiba
)
print(economics19_dffitsRezultatai[economics19_dffitsItakingi, ])

plot(economics19_dffits,
     type = "h",
     main = "Standartizuotos DfFits reiksmes",
     ylab = expression(Std.DfFit[i]),
     xlab = "Stebejimo numeris",
     col  = ifelse(abs(economics19_dffits) > economics19_dffitsRiba, "red", "steelblue"),
     lwd  = 2,
     ylim = c(min(economics19_dffits) - 0.1, max(economics19_dffits) + 0.1))

abline(h =  economics19_dffitsRiba, lty = 2, col = "red", lwd = 1.5)
abline(h = -economics19_dffitsRiba, lty = 2, col = "red", lwd = 1.5)
abline(h = 0, col = "gray50")

text(economics19_dffitsItakingi, economics19_dffits[economics19_dffitsItakingi],
     labels = names(economics19_dffits)[economics19_dffitsItakingi],
     pos = 3, col = "red", cex = 0.8)

legend("topright",
       legend = c(paste("Riba ±", round(economics19_dffitsRiba, 3)), "Itakingas", "Normalus"),
       lty    = c(2, 1, 1),
       col    = c("red", "red", "steelblue"),
       lwd    = 2)




######################################################################################################################################
#  - Suraskite įtakingus stebinius pagal DfBetas reikšmes.
#
# • DfBetas - kiek i-ojo stebinio pašalinimas pakeičia βj įvertį (standartizuota); kiekvienam koeficientui ir laisvajam nariui.
# • Riba |DfBetas| > 2/√n - pašalinimas reikšmingai keičia įvertį
######################################################################################################################################
# • dfbetas(modelis) - DfBetas matrica: eilutės - stebiniai, stulpeliai - koeficientai.
# • library(dplyr); %>% - kairės rezultatą perduoda dešinės funkcijai.
# • filter(if_any(`(Intercept)`:c1, ~ abs(.) > riba)) - eilutės, kuriose bent viename stulpelyje |reikšmė| > riba.
# • mutate(across(`(Intercept)`:c1, ~ round(., 4))) - suapvalina tuos stulpelius.
# • ncol(), colnames() - stulpelių skaičius ir vardai; matrica[, j] - j-asis stulpelis.
######################################################################################################################################
# • Grafike kiekvienas brūkšnys - stebinio DfBetas (b - b(-i)) / std(-i), (b - koeficientas su visais stebiniais, b(-i) - koeficientas
#   be i-ojo stebinio, std(-i) - koeficiento standartinis nuokrypis be i-ojo stebinio): kiek pašalinus stebinį pasikeistų koeficientas, 
#   matuojant std vienetais (ten kur yra (-) ten padidedu, kur teigimas, ten pamazetu).
######################################################################################################################################
economics19_dfbetas <- dfbetas(economics19_modelis2)
head(economics19_dfbetas)

economics19_dfbetasRiba <- 2 / sqrt(economics19_n)

economics19_dfbetasRezultatai <- as.data.frame(economics19_dfbetas)
economics19_dfbetasRezultatai$stebejimas <- rownames(economics19_dfbetas)

library(dplyr)

economics19_dfbetasVirsRibos <- economics19_dfbetasRezultatai %>%
  filter(if_any(`(Intercept)`:c1, ~ abs(.) > economics19_dfbetasRiba)) %>%
  mutate(across(`(Intercept)`:c1, ~ round(., 4)))
economics19_dfbetasVirsRibos
nrow(economics19_dfbetasVirsRibos)

par(mfrow = c(2, 3))

for (j in 1:ncol(economics19_dfbetas))
{
  economics19_reiksmes <- economics19_dfbetas[, j]
  
  plot(economics19_reiksmes,
       type = "h",
       main = paste("DfBetas:", colnames(economics19_dfbetas)[j]),
       ylab = expression(Std.DfBetas[ji]),
       xlab = "Stebejimo numeris",
       col  = ifelse(abs(economics19_reiksmes) > economics19_dfbetasRiba, "red", "steelblue"),
       lwd  = 2,
       ylim = c(min(economics19_reiksmes) - 0.05, max(economics19_reiksmes) + 0.05))
  
  abline(h =  economics19_dfbetasRiba, lty = 2, col = "red", lwd = 1.5)
  abline(h = -economics19_dfbetasRiba, lty = 2, col = "red", lwd = 1.5)
  abline(h = 0, col = "gray50")
}




######################################################################################################################################
#  - Patobulinkite prielaidų netenkinantį modelį.
#
# • Kai RESET rodo netinkamą formą, pagal liekanų grafikus pridedamas regresoriaus kvadratas ar sąveika; kiekvienas tikrinamas
#   atskirai.
# • Liekanų pagal regresorių grafike: lenktas raštas - trūksta kvadrato; skirtingos c1 grupių tendencijos - sąveikos su c1.
# • Sąveika su pseudokintamuoju (D·X) - X įtaka Y skiriasi tarp grupių (skirtingi nuolydžiai), koeficientas - skirtumo dydis;
#   modelyje Y = β0 + β1X + β2(D·X) + ε atkarpos vienodos.
######################################################################################################################################
# • == - lygybė (TRUE, jei lygu).
# • I(x3^2) - x3 kvadratas, I(x2 * c1) - x2 ir c1 sandauga (sąveika); I() igalina aritmetinius simbolius ^, *
# • as.formula() - formulė iš teksto (paste() rezultato).
# • data.frame(..., p = NA) - NA - dar neapskaičiuota reikšmė, užpildoma cikle.
# • lentele$stulpelis[i] <- reikšmė - įrašo į i-ąją eilutę.
# • summary(modelis)$coefficients[narys, 4] - eilutės „narys“ Pr(>|t|); $adj.r.squared
######################################################################################################################################
# • Liekanų grafikuose raudoni taškai - c1 = 1, mėlyni - c1 = 0.
# • economics19_nariuPatikra: narys - pridėtas narys, p - jo p reikšmė, adjR2 ir RESET_p - papildyto modelio koreguotasis R²
#   ir RESET p reikšmė.
# • summary(): I(x3^2) - x3² koeficientas, I(x2 * c1) - sąveikos x2·c1 koeficientas.
######################################################################################################################################
par(mfrow = c(1, 3))

for (x in c("x1", "x2", "x3"))
{
  plot(economics19_beIsskirciu[[x]], economics19_liekanos, pch = 19,
       col = ifelse(economics19_beIsskirciu$c1 == 1, "red", "steelblue"),
       main = paste("Liekanos pagal", x), xlab = x, ylab = "Liekanos")
  abline(h = 0)
}

economics19_nariai <- c("I(x1^2)", "I(x2^2)", "I(x3^2)", "I(x1 * c1)", "I(x2 * c1)", "I(x3 * c1)",
                        "I(x1 * x2)", "I(x1 * x3)", "I(x2 * x3)")

economics19_nariuPatikra <- data.frame(narys = economics19_nariai, t_test_p = NA, adjR2 = NA, RESET_p = NA)

for (i in 1:length(economics19_nariai))
{
  economics19_bandomasis <- lm(as.formula(paste("y ~ x1 + x2 + x3 + c1 +", economics19_nariai[i])),
                               data = economics19_beIsskirciu)
  
  economics19_nariuPatikra$t_test_p[i]  <- summary(economics19_bandomasis)$coefficients[economics19_nariai[i], 4]
  economics19_nariuPatikra$adjR2[i]   <- summary(economics19_bandomasis)$adj.r.squared
  economics19_nariuPatikra$RESET_p[i] <- resettest(economics19_bandomasis, power = 2:3, type = "fitted")$p.value
}
print(economics19_nariuPatikra, digits = 3)

economics19_modelis3 <- lm(y ~ x1 + x2 + x3 + c1 + I(x3^2) + I(x2 * c1), data = economics19_beIsskirciu)
summary(economics19_modelis3)

economics19_modelis3BeC1 <- lm(y ~ x1 + x2 + x3 + I(x3^2) + I(x2 * c1), data = economics19_beIsskirciu)
summary(economics19_modelis3BeC1)

economics19_modelis3BeC1X3 <- lm(y ~ x1 + x2 + I(x3^2) + I(x2 * c1), data = economics19_beIsskirciu)
summary(economics19_modelis3BeC1X3)

economics19_galutinisModelis <- lm(y ~ x1 + I(x3^2) + I(x2 * c1), data = economics19_beIsskirciu)
summary(economics19_galutinisModelis)




######################################################################################################################################
#  - Patikrinkite patobulinto modelio prielaidas.
######################################################################################################################################
economics19_galutinesLiekanos <- residuals(economics19_galutinisModelis)

par(mfrow = c(2, 3))
hist(economics19_galutinesLiekanos, breaks = 30, freq = FALSE, main = "Galutinio modelio liekanu histograma",
     xlab = "Liekanos")
qqPlot(economics19_galutinisModelis, main = "Galutinio modelio liekanu QQ grafikas")
plot(economics19_galutinisModelis, which = 1)
plot(economics19_galutinisModelis, which = 3)
plot(economics19_galutinesLiekanos, type = "b", main = "Liekanos pagal stebiniu eile", xlab = "Stebinio eile",
     ylab = "Liekanos")
abline(h = 0, col = "red")
par(mfrow = c(1, 1))

shapiro.test(economics19_galutinesLiekanos)
t.test(economics19_galutinesLiekanos)
resettest(economics19_galutinisModelis, power = 2:3, type = "fitted")
bptest(economics19_galutinisModelis)
skedastic::white(economics19_galutinisModelis, interactions = TRUE)
dwtest(economics19_galutinisModelis, alternative = "two.sided")
outlierTest(economics19_galutinisModelis)
vif(economics19_galutinisModelis)
sum(cooks.distance(economics19_galutinisModelis) > 4 / nobs(economics19_galutinisModelis))




######################################################################################################################################
#  - Apskaičiuokite modelio kokybės rodiklius.
#
# • Daugialypėje regresijoje atitiktis vertinama pagal koreguotąjį R² (R²adj): atsižvelgia į regresorių skaičių ir imties
#   dydį, pridėjus regresorių, R²adj gali sumažėti
######################################################################################################################################
# • summary(modelis)$fstatistic - F statistika ir laisvės laipsniai; pf(F, df1, df2, lower.tail = FALSE) - jos p reikšmė.
#     lower.tail = FALSE - grąžinama tikimybė gauti esamą ar didesnį F, jei H0 teisinga (p reikšmė).
######################################################################################################################################
# • economics19_kokybe: R2, adjR2, std prieš patobulinimą ir galutinio modelio.
# • fstatistic: value - F, numdf (numerator df, skaitiklio laisvės laipsniai) = K, regresorių skaičius, 
#   dendf (denominator df, vardiklio laisvės laipsniai) = n − K − 1
# • pf(): 0 - p mažesnė už mažiausią kompiuterio skaičių (summary() rodo < 2.2e-16).
######################################################################################################################################
economics19_kokybe <- data.frame(
  modelis = c("pries patobulinima", "galutinis"),
  R2      = c(summary(economics19_modelis2)$r.squared, summary(economics19_galutinisModelis)$r.squared),
  adjR2   = c(summary(economics19_modelis2)$adj.r.squared, summary(economics19_galutinisModelis)$adj.r.squared),
  std      = c(sigma(economics19_modelis2), sigma(economics19_galutinisModelis))
)
print(economics19_kokybe, digits = 4)

economics19_F <- summary(economics19_galutinisModelis)$fstatistic
economics19_F
pf(economics19_F[1], economics19_F[2], economics19_F[3], lower.tail = FALSE)




######################################################################################################################################
#  - Apskaičiuokite modelio koeficientų taškinius įverčius ir 95 % pasikliautinuosius intervalus.
#
# • Taškiniai įverčiai - išvados imčiai; pasikliautinieji intervalai - populiacijai.
######################################################################################################################################
# • I(x3^2): teigiamas koeficientas - tas pats x3 pokytis didesnėms x3 reikšmėms duoda didesnį y pokytį.
# • I(x2 * c1) - x2 koeficientas išsivysčiusiems regionams (c1 = 1); besivystantiems (c1 = 0) narys lygus 0, x2 lygtyje nėra.
######################################################################################################################################
coef(economics19_galutinisModelis)
confint(economics19_galutinisModelis, level = 0.95)




######################################################################################################################################
#  - Laisvai pasirinktoms nepriklausomų kintamųjų reikšmėms apskaičiuokite y prognozę ir jos 95 % prognozavimo intervalą.
######################################################################################################################################
# • data.frame(x1 = 5, x2 = 5, x3 = 5, c1 = 1) - pasirinktas taškas; reikia visų formulės kintamųjų (ir x2, c1 dėl I(x2 * c1)).
######################################################################################################################################
economics19_xp <- data.frame(x1 = 5, x2 = 5, x3 = 5, c1 = 1)

economics19_prognozesPI <- predict(economics19_galutinisModelis, newdata = economics19_xp, interval = "prediction",
                                   level = 0.95)
round(economics19_prognozesPI, 2)







######################################################################################################################################
#  9 uzd:
#  Nuskaitykite Business.csv duomenų failą kvantilinės regresijos analizei atlikti. Iš failo ištrinkite eilutes nuo N * 100 iki
#  N * 300 imtinai, čia N - jūsų varianto numeris). Priklausomas kintamasis ir nepriklausomi kintamieji nurodyti žemiau lentelėje.
#  |-----------------------|----------------|-------------------------------------------|
#  | Kintamasis            | Tipas          | Aprašymas                                 |
#  |-----------------------|----------------|-------------------------------------------|
#  | Monthly_Revenue       | Priklausomas   | Įmonės mėnesio pajamos.                   |
#  | Marketing_Spend       | Nepriklausomas | Mėnesio išlaidos rinkodaros veiklai.      |
#  | Product_Quality       | Nepriklausomas | Subjektyvus produkto kokybės įvertinimas. |
#  | Employee_Satisfaction | Nepriklausomas | Vidutinis darbuotojų pasitenkinimo balas. |
#  |-----------------------|----------------|-------------------------------------------|
#  Sudarykite geriausią kvantilinės regresijos modelį priklausomo kintamojo medianai. Įvardinkite kokius veiksmus atlikote
#  sudarydami kvantilinės regresijos modelį. Ar duomenyse yra išskirčių? Pakomentuokite koeficientų įverčius ir jų
#  pasikliautinuosius intervalus. Pavaizduokite kintamųjų išsibarstymo grafikus, regresijos lygtis. Iš galutinės regresijos
#  lygties (ją užrašykite) parašykite bent tris išvadas, laisvai pasirinkus nepriklausomų kintamųjų vertes.
#
#  - Nuskaitykite duomenų failą business.csv.
#  - Ištrinkite eilutes nuo 1900 (19 * 100) iki 5700 (19 * 300) imtinai.
#  - Nubraižykite kintamųjų išsibarstymo grafikus.
#  - Sudarykite pilną medianos (tau = 0.5) kvantilinės regresijos modelį su visais nepriklausomais kintamaisiais.
#  - Suraskite išskirtis ir įtakingus stebinius.
#  - Palyginkite modelio su išskirtimis ir be jų koeficientus.
#  - Atrinkite reikšmingus modelio kintamuosius.
#  - Patikrinkite, ar modelį pagerina kvadratiniai nariai ir sąveika.
#  - Apskaičiuokite galutinio modelio koeficientų įverčius ir 95 % pasikliautinuosius intervalus.
#  - Pavaizduokite regresijos lygtis.
#  - Laisvai pasirinktoms nepriklausomų kintamųjų reikšmėms apskaičiuokite prognozuojamas Monthly_Revenue medianas.
######################################################################################################################################




######################################################################################################################################
#  - Nuskaitykite duomenų failą business.csv.
######################################################################################################################################
business <- read.csv("business.csv")
str(business)
summary(business)




######################################################################################################################################
#  - Ištrinkite eilutes nuo 1900 (19 * 100) iki 5700 (19 * 300) imtinai.
######################################################################################################################################
business19 <- business[-(1900:5700), ]
nrow(business19)
business19[1898:1901, ]




######################################################################################################################################
#  - Nubraižykite kintamųjų išsibarstymo grafikus.
######################################################################################################################################
pairs(business19, pch = 19, col = adjustcolor('steelblue', alpha.f = 0.3), cex = 0.4,
      main = 'Kintamuju issibarstymo grafikai', cex.labels = 0.9)




######################################################################################################################################
#  - Sudarykite pilną medianos (tau = 0.5) kvantilinės regresijos modelį su visais nepriklausomais kintamaisiais.
#
# • Kvantilinė regresija modeliuoja pasirinktą Y kvantilį; medianinė - 0.5 kvantilį (medianą).
# • Tinka ir esant nedidelėms išskirtims; heteroskedastiškumas jai beveik neturi įtakos.
# • βj - Y medianos pokytis, Xj padidėjus vienetu.
# • H0: βj = 0 (Xj neturi įtakos Y medianai), Ha: βj ≠ 0.
######################################################################################################################################
# • summary(modelis, se = "boot", R = 500) - koeficientų lentelė; se - standartinių paklaidų metodas: "boot" - bootstrap
#   (R = 500 kartų), "nid" - retumo (sparsity) metodas.
######################################################################################################################################
# • Value - įvertis
######################################################################################################################################
library(quantreg)

business19_pilnasModelis <- rq(Monthly_Revenue ~ Marketing_Spend + Product_Quality + Employee_Satisfaction,
                               data = business19, tau = 0.5)
set.seed(19)
summary(business19_pilnasModelis, se = "boot", R = 500)




######################################################################################################################################
#  - Suraskite išskirtis ir įtakingus stebinius.
#
# • Kvantilinė regresija nejautri Y išskirtims, bet jautri didelio sverto X taškams.
# • MAD - medianinis absoliutusis nuokrypis (kiek liekanos paprastai nutolsta nuo centro (medianos), 
#     apskaičiuojamas trimis žingsniais: 
#       randama liekanų mediana,
#       apskaičiuojama, kiek kiekviena liekana nuo jos nutolusi (absoliučiu dydžiu),
#       paimama tų nuotolių mediana.
# • Išskirtis - |liekana / MAD| > 2
# • Svertas (leverage, hᵢᵢ) - kiek stebinio x reikšmės nutolusios nuo kitų stebinių x reikšmių centro. Kuo stebinys 
#   „nuošalesnis“ x erdvėje, tuo didesnis jo svertas, ir tuo stipriau jis gali patraukti regresijos tiesę į save.
# • Įtakingas stebinys - svertas > 2p/n (p - koeficientų skaičius su laisvuoju nariu (tas kur be nezinomojo)).
######################################################################################################################################
# • resid(modelis) - liekanos; mad() - MAD.
# • hatvalues(lm(...)) - sverto reiksmes.
# • & - abi sąlygos teisingos.
# • geom_hline(yintercept = ...), geom_vline(xintercept = ...) - horizontalios ir vertikalios linijos
# • aes(shape = ...) - taškų forma pagal stulpelį; scale_color_manual() - spalvos.
######################################################################################################################################
# • Pirmasis skaičius - riba 2p/n;
# • head() - pirmosios išskirčių ir įtakingų eilutės; paskutinė lentelė - visi, kurie yra abu.
# • Grafike punktyrinės linijos - ±2 ir sverto riba;
######################################################################################################################################
business19$residual    <- resid(business19_pilnasModelis)
business19$sresidual   <- business19$residual / mad(business19$residual)
business19$leverage    <- hatvalues(lm(Monthly_Revenue ~ Marketing_Spend + Product_Quality + Employee_Satisfaction,
                                       data = business19))
business19_svertoRiba  <- 2 * length(coef(business19_pilnasModelis)) / nrow(business19)

business19$is_outlier  <- abs(business19$sresidual) > 2
business19$is_leverage <- business19$leverage > business19_svertoRiba

round(business19_svertoRiba, 4)
sum(business19$is_outlier)
sum(business19$is_leverage)
sum(business19$is_outlier & business19$is_leverage)

head(business19[business19$is_outlier, ])
head(business19[business19$is_leverage, ])
business19[business19$is_outlier & business19$is_leverage, ]

library(ggplot2)

business19_grafikas <- data.frame(leverage  = business19$leverage,
                                  sresidual = business19$sresidual,
                                  tipas     = ifelse(business19$is_outlier & business19$is_leverage, "Isskirtis ir itakingas",
                                                     ifelse(business19$is_outlier, "Isskirtis",
                                                            ifelse(business19$is_leverage, "Itakingas", "Iprastas"))))
business19_grafikas <- business19_grafikas[order(business19_grafikas$tipas != "Iprastas"), ]

ggplot(business19_grafikas, aes(x = leverage, y = sresidual, color = tipas)) +
  geom_point(size = 1.5) +
  geom_hline(yintercept = c(-2, 2), linetype = "dashed") +
  geom_vline(xintercept = business19_svertoRiba, linetype = "dashed") +
  scale_color_manual(values = c("Iprastas" = "gray70", "Isskirtis" = "blue",
                                "Itakingas" = "orange", "Isskirtis ir itakingas" = "red"), name = "Stebinys") +
  labs(title = "Svertas ir standartizuotos liekanos",
       x = "Svertas (leverage)", y = "Standartizuotos liekanos") +
  theme_bw()




######################################################################################################################################
#  - Palyginkite modelio su išskirtimis ir be jų koeficientus.
#
# • Išskirčių nešaliname vien todėl, kad jos retos ar blogina rodiklius (R², p); paliktas išskirtis reikia paminėti.
######################################################################################################################################
# • rbind() - sujungia vektorius kaip lentelės eilutes.
######################################################################################################################################
business19_beIsskirciu <- business19[!business19$is_outlier, ]

business19_modelisBeIsskirciu <- rq(Monthly_Revenue ~ Marketing_Spend + Product_Quality + Employee_Satisfaction,
                           data = business19_beIsskirciu, tau = 0.5)

round(rbind(suIsskirtimis = coef(business19_pilnasModelis), beIsskirciu = coef(business19_modelisBeIsskirciu)), 4)




######################################################################################################################################
#  - Atrinkite reikšmingus modelio kintamuosius.
#
# • LASSO - atranka, kai visi koeficientai kartu „baudžiami“ ir traukiami link 0; kuo didesnis λ, tuo daugiau silpnų kintamųjų
#   koeficientų tampa 0 (kintamieji pašalinami); λ = 0 - pilnas modelis.
# • λ parenkamas kryžminiu tikrinimu (CV):
#     ◦ duomenys padalijami į 10 dalių; modelis sudaromas iš 9, prognozuojama likusi; kartojama 10 kartų su kiekviena dalimi;
#     ◦ CV λ klaida - 10 prognozės klaidų vidurkis
#     ◦ lambda1se (rekomenduojamas modelis) - didžiausias λ, kurio CV klaida neviršija minimumo (maziausia gauta CV klaida) +
#                                                                                                                        1 klaidosSTD 
######################################################################################################################################
# • as.matrix() - lentelė → matrica.
# • rq.pen.cv(x, y, tau = 0.5, penalty = "LASSO") - LASSO kvantilinė regresija su CV; x - regresorių matrica,
#   y - priklausomas kintamasis. išbando daug λ reikšmių iš eilės (λ seka) ir kiekvienai apskaičiuoja koeficientus
#       $btr$lambda1se – iš tos sekos parinkta λ reikšmė (lambda1se).
#       $btr$lambda1seIndex – kelinta ji sekoje (pvz., 12-oji).
# coef(business19_lasso$fit)[, business19_lasso$btr$lambda1seIndex] - koeficientai po LASSO baudimo
######################################################################################################################################
library(rqPen)

business19_x <- as.matrix(business19[, c("Marketing_Spend", "Product_Quality", "Employee_Satisfaction")])
business19_y <- business19$Monthly_Revenue

set.seed(19)
business19_lasso <- rq.pen.cv(business19_x, business19_y, tau = 0.5, penalty = "LASSO")

business19_lasso$btr$lambda1se
business19_lasso$btr$lambda1seIndex
coef(business19_lasso$fit)[, business19_lasso$btr$lambda1seIndex]

business19_modelis <- rq(Monthly_Revenue ~ Marketing_Spend + Product_Quality, data = business19, tau = 0.5)
set.seed(19)
summary(business19_modelis, se = "boot", R = 500)




######################################################################################################################################
#  - Patikrinkite, ar modelį pagerina kvadratiniai nariai ir sąveika.
#
# • X ir X² stipriai koreliuoti, todėl naudojamas centruotas Xc = X - X̄ ir (Xc)².
# • Kiekybinių kintamųjų sąveika (X1·X2) - vieno įtaka Y priklauso nuo kito reikšmės.
######################################################################################################################################
business19$Marketing_c <- business19$Marketing_Spend - mean(business19$Marketing_Spend)
business19$Quality_c   <- business19$Product_Quality - mean(business19$Product_Quality)

business19_nariai <- c("I(Marketing_c^2)", "I(Quality_c^2)", "I(Marketing_c * Quality_c)")

business19_nariuPatikra <- data.frame(narys = business19_nariai, t_valiue_p = NA)

for (i in 1:length(business19_nariai))
{
  business19_bandomasis <- rq(as.formula(paste("Monthly_Revenue ~ Marketing_c + Quality_c +", business19_nariai[i])),
                              data = business19, tau = 0.5)
  
  business19_nariuPatikra$t_valiue_p[i] <- summary(business19_bandomasis, se = "nid")$coefficients[business19_nariai[i], 4]
}
print(business19_nariuPatikra, digits = 3)




######################################################################################################################################
#  - Apskaičiuokite galutinio modelio koeficientų įverčius ir 95 % pasikliautinuosius intervalus.
######################################################################################################################################
# • santrauka$coefficients[, 1], [, 2] - Value ir Std. Error stulpeliai.
# • qnorm(0.975) - standartinio normaliojo skirstinio 0.975 kvantilis (≈ 1.96); PI = įvertis ± 1.96·Std. Error.
######################################################################################################################################
set.seed(19)
business19_santrauka <- summary(business19_modelis, se = "boot", R = 500)
business19_koef      <- business19_santrauka$coefficients

business19_PI <- cbind(ivertis   = business19_koef[, 1],
                       apatine   = business19_koef[, 1] - qnorm(0.975) * business19_koef[, 2],
                       virsutine = business19_koef[, 1] + qnorm(0.975) * business19_koef[, 2])
round(business19_PI, 4)




######################################################################################################################################
#  - Pavaizduokite regresijos lygtis.
######################################################################################################################################
# • rep(reikšmė, 200) - reikšmė 200 kartų
# • predict(modelis, ..., interval = "confidence") - prognozuotos medianos (fit) ir jų 95 % PI (lower, higher)
# • x = .data[[kintamasis]] - aes() viduje stulpelis, kurio vardas yra kintamajame.
######################################################################################################################################
# • Raudona linija - medianos regresijos lygtis, juosta - jos 95 % pasikliautinoji juosta.
######################################################################################################################################
business19_lygtiesGrafikas <- function(kintamasis)
{
  business19_seka <- data.frame(Marketing_Spend = rep(median(business19$Marketing_Spend), 200),
                                Product_Quality = rep(median(business19$Product_Quality), 200))
  business19_seka[[kintamasis]] <- seq(min(business19[[kintamasis]]), max(business19[[kintamasis]]), length.out = 200)
  
  business19_juosta <- predict(business19_modelis, newdata = business19_seka, interval = "confidence", level = 0.95)
  business19_seka$fit    <- business19_juosta[, "fit"]
  business19_seka$lower  <- business19_juosta[, "lower"]
  business19_seka$higher <- business19_juosta[, "higher"]
  
  ggplot() +
    geom_point(data = business19, aes(x = .data[[kintamasis]], y = Monthly_Revenue),
               color = "steelblue", alpha = 0.2, size = 0.8) +
    geom_ribbon(data = business19_seka, aes(x = .data[[kintamasis]], ymin = lower, ymax = higher),
                fill = "red", alpha = 0.3) +
    geom_line(data = business19_seka, aes(x = .data[[kintamasis]], y = fit), color = "red", linewidth = 1.1) +
    labs(title = paste("Medianos regresijos lygtis:", kintamasis), x = kintamasis, y = "Monthly_Revenue") +
    theme_bw()
}

print(business19_lygtiesGrafikas("Marketing_Spend"))
print(business19_lygtiesGrafikas("Product_Quality"))




######################################################################################################################################
#  - Laisvai pasirinktoms nepriklausomų kintamųjų reikšmėms apskaičiuokite prognozuojamas Monthly_Revenue medianas.
#
# • Tai sąlyginės medianos: kiekvienai X reikšmių kombinacijai yra sava Y mediana. Pvz., įmonių su Marketing_Spend = 40000 ir 
#   Product_Quality = 5 pajamų mediana kitokia nei įmonių su 60000 ir 9
# • Prognozuota mediana: 50 % stebinių su tokiomis X reikšmėmis turi Y ne didesnį už ją.
######################################################################################################################################
business19_xp <- data.frame(Marketing_Spend = c(40000, 50000, 60000), Product_Quality = c(5, 7, 9))

business19_prognoze <- predict(business19_modelis, newdata = business19_xp, interval = "confidence", level = 0.95)
round(cbind(business19_xp, business19_prognoze), 2)
