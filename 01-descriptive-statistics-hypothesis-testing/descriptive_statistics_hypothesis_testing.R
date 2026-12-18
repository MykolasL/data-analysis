# install.packages("...")
library(haven)
library(e1071)
######################################################################################################################################
#  1 uzd:
#  - Duota duomenų matrica TESTAS. Toliau dirbkite su matrica TESTAS_N iš kurios pašalintos eilutes eilutės N*2 iki N*2+49
#    imtinai, čia N jūsų varianto numeris.
######################################################################################################################################
TESTAS<-read_sas("testas.sas7bdat")
N<-19

# '-'pradzioje reiskia, kad ismeta eilutes: [eil, stulp]
TESTAS_N<-TESTAS[-((N * 2):(N * 2 + 49)), ] 





######################################################################################################################################
#  2 uzd:
#  - Pagal imties X11 duomenis raskite empirinį skirstinį santykinių dažnių lentele. Parašykite komentarą.
#  - Raskite X11 empirinius skirstinius kiekvienai kintamojo X10 reikšmei. Parašykite komentarą.
######################################################################################################################################
#  - Pagal imties X11 duomenis raskite empirinį skirstinį santykinių dažnių lentele. Parašykite komentarą.
x11_dazniai<-table(TESTAS_N$X11)
x11_santykiniaiDazniai<-prop.table(x11_dazniai)
x11_dazniai
x11_santykiniaiDazniai

#  - Raskite X11 empirinius skirstinius kiekvienai kintamojo X10 reikšmei. Parašykite komentarą.
# sudaro lentele, kur X10 - eil, X11 - stulp
x11_x10_dazniai<-table(TESTAS_N$X10, TESTAS_N$X11)
x11_x10_dazniai

# margin=1 padaro, kad daznis butu skaiciuojamas kiekvienai eilutei
x11_x10_santykiniaiDazniai<-prop.table(x11_x10_dazniai, margin=1)
x11_x10_santykiniaiDazniai





######################################################################################################################################
#  3 uzd:
#  - Suskaičiuokite kintamojo X2 skaitines charakteristikas.
#  - Pagal suskaičiuotas Mode-Median-Skewness-Kurtosis parašykite išvadą apie populiacijos skirstinio panašumą į normalųjį.
######################################################################################################################################
#  - Suskaičiuokite kintamojo X2 skaitines charakteristikas.
x2_reiksmiuSK <- length(TESTAS_N$X2)
x2_vidurkis <- mean(TESTAS_N$X2)
x2_dispersija <- var(TESTAS_N$X2)
x2_stNuokrypis <- sd(TESTAS_N$X2)
x2_min <- min(TESTAS_N$X2)
x2_q1 <- quantile(TESTAS_N$X2, 0.25)
x2_mediana <- median(TESTAS_N$X2)
x2_q3 <- quantile(TESTAS_N$X2, 0.75)
x2_max <- max(TESTAS_N$X2)
x2_dazniai <- table(TESTAS_N$X2)

# grazina dazniu lenteles dazniausiai pasikartojancia reiksme ir jos pozicija
x2_moda<-names(which.max(x2_dazniai))

# jei duomenys simetriski(kaire puse panasi i desine), tada simetriskumas arti 0
# jei daugiau duomenu KAIREJE, tada simetriskumas TEIGIAMAS(+)
# jei daugiau duomenu DESINEJE, tada simetriskumas NEIGIAMAS(-)
x2_simetriskumas<-skewness(TESTAS_N$X2)

# kiek daug yra isskirtiniu reiksmiu
x2_ekscesoKoeficientas<-kurtosis(TESTAS_N$X2)

# vidurkis - Lyginama su mediana ir moda: kuo artimesni, tuo didesnis simetrijos požymis.
# dispersija - Nesusiję su normalumo tyrimu.
# stNuokrypis - Nesusiję su normalumo tyrimu.
# min - Nesusiję su normalumo tyrimu.
# q1 - Nesusiję su normalumo tyrimu.
# mediana - Lyginama su vidurkiu ir moda: kuo artimesni, tuo didesnis simetrijos požymis.
# q3 - Nesusiję su normalumo tyrimu.
# max - Nesusiję su normalumo tyrimu.
# moda - Lyginama su mediana ir vidurkiu: kuo artimesni, tuo didesnis simetrijos požymis.
# simetriskumas (skewness) - Arti 0 → panašu į normalųjį.
# ekscesoKoeficientas (kurtosis) - Arti 0 → panašu į normalųjį.





######################################################################################################################################
#  4 uzd:
#  - Pavaizduokite kintamojo X2 empirinį skirstinį histograma.
#  - Įvertinkite X2 pagrindines skaitines charakteristikas.
#  - Nubraižykite stačiakampę diagramą.
#  - Nubraižykite Q-Q grafiką.
#  - Apskaičiuokite populiacijos vidurkio 90% simetrinį dvipusį pasikliautinąjį intervalą.
#  - Apskaičiuokite populiacijos dispersijos ir standartinio nuokrypio 90% simetrinius dvipusius pasikliautinuosius intervalus.
#  - Apskaičiuokite 0,1 0,5 0,75 kvantilių 90% simetrinius dvipusius pasikliautinuosius intervalus.
#  - Parašykite išvadas.
######################################################################################################################################
#  - Pavaizduokite kintamojo X2 empirinį skirstinį histograma.
# probability - padaro, kad y asyje rodytu tankuma
hist(TESTAS_N$X2, probability=TRUE, col='red', main="X2", xlab="X2 values")

#  - Nubraižykite stačiakampę diagramą.
boxplot(TESTAS_N$X2, main="X2 quantiles", ylab="X2 values")

#  - Nubraižykite Q-Q grafiką.
# kuo taskai arciau istrizos linijos, tuo duomenys panasesni i normaluji pasiskirtyma
# qqline - uzdeda normaliojo skirtinio linija Q-Q grafike
qqnorm(TESTAS_N$X2, main="X2 Q-Q")
qqline(TESTAS_N$X2, col='red')

#  - Apskaičiuokite populiacijos vidurkio 90% simetrinį dvipusį pasikliautinąjį intervalą.
alpha<-0.1 # tikimybe, esant teisingai hipotezei ja atmesti
stujudento_q<-qt(1-alpha/2, df = x2_reiksmiuSK - 1)# df - laisves laipsniai
vidurkio_apatineRiba<-x2_vidurkis - stujudento_q*x2_stNuokrypis/sqrt(x2_reiksmiuSK)
vidurkio_virsutineRiba<-x2_vidurkis + stujudento_q*x2_stNuokrypis/sqrt(x2_reiksmiuSK)
vidurkio_apatineRiba
vidurkio_virsutineRiba

#  - Apskaičiuokite populiacijos dispersijos ir standartinio nuokrypio 90% simetrinius dvipusius pasikliautinuosius intervalus.
chi2_apatinis_q<-qchisq(1-alpha/2, df=x2_reiksmiuSK-1)
chi2_virsutinis_q<-qchisq(alpha/2, df=x2_reiksmiuSK-1)
dispersijos_apatineRiba<-(x2_reiksmiuSK-1)*x2_dispersija/chi2_apatinis_q
dispersijos_virsutineRiba<-(x2_reiksmiuSK-1)*x2_dispersija/chi2_virsutinis_q
dispersijos_apatineRiba
dispersijos_virsutineRiba

st_nuokrypio_apatineRiba <- sqrt(dispersijos_apatineRiba)
st_nuokrypio_virsutineRiba <- sqrt(dispersijos_virsutineRiba)
st_nuokrypio_apatineRiba
st_nuokrypio_virsutineRiba

#  - Apskaičiuokite 0,1 0,5 0,75 kvantilių 90% simetrinius dvipusius pasikliautinuosius intervalus.
q1<-0.1
q2<-0.5
q3<-0.75
normaliojoSkirstinio_q1<-qnorm(q1)
normaliojoSkirstinio_q2<-qnorm(q2)
normaliojoSkirstinio_q3<-qnorm(q3)
normaliojoQ1_apatineRiba<-x2_vidurkis+normaliojoSkirstinio_q1*x2_stNuokrypis-stujudento_q*
  x2_stNuokrypis/sqrt(x2_reiksmiuSK)
normaliojoQ1_virsutineRiba<-x2_vidurkis+normaliojoSkirstinio_q1*x2_stNuokrypis+stujudento_q*
  x2_stNuokrypis/sqrt(x2_reiksmiuSK)

normaliojoQ2_apatineRiba<-x2_vidurkis+normaliojoSkirstinio_q2*x2_stNuokrypis-stujudento_q*
  x2_stNuokrypis/sqrt(x2_reiksmiuSK)
normaliojoQ2_virsutineRiba<-x2_vidurkis+normaliojoSkirstinio_q2*x2_stNuokrypis+stujudento_q*
  x2_stNuokrypis/sqrt(x2_reiksmiuSK)

normaliojoQ3_apatineRiba<-x2_vidurkis+normaliojoSkirstinio_q3*x2_stNuokrypis-stujudento_q*
  x2_stNuokrypis/sqrt(x2_reiksmiuSK)
normaliojoQ3_virsutineRiba<-x2_vidurkis+normaliojoSkirstinio_q3*x2_stNuokrypis+stujudento_q*
  x2_stNuokrypis/sqrt(x2_reiksmiuSK)





######################################################################################################################################
#  5 uzd:
#  - Pagal imties X4 duomenis patikrinkite hipotezes apie populiacijos vidurkį.
#  - H0: µ4 = 5.5 su Ha: µ4 ≠ 5.5, su α = 0.05. Ar kintamojo X4 vidurkis statistiškai reikšmingai skiriasi nuo 5.5?
#  - H0: µ4 = 5.0 su Ha: µ4 ≠ 5.0, su α = 0.08. Ar kintamojo X4 vidurkis statistiškai reikšmingai skiriasi nuo 5.0?
######################################################################################################################################
#  - Pagal imties X4 duomenis patikrinkite hipotezes apie populiacijos vidurkį.
# tikrina ar pasiskirtymas normalusis (W - kuo arciau 1, tuo duomenys panasesni i normaluji
# pasiskirstyma; p - tikimybe konkretaus ivykio rementis hipoteze; 
# jei p < alpha => normaluma atmetam)
# jei pasiskirtymas normalusis --> naudojam t.test, jei ne --> wilcox.test
shapiro.test(TESTAS_N$X4)

# tikrina kiek duomenu mediana(vidurine reiksme) skiriasi nuo 'mu' reiksmes
# V — kiek stipriai duomenys "traukia" į viršų nuo mu, sudėjus visų virš-mu 
#     esančių reikšmių tolumo vietas.
#  - H0: µ4 = 5.5 su Ha: µ4 ≠ 5.5, su α = 0.05. Ar kintamojo X4 vidurkis statistiškai reikšmingai skiriasi nuo 5.5?
wilcox.test(TESTAS_N$X4, mu=5.5)
#  - H0: µ4 = 5.0 su Ha: µ4 ≠ 5.0, su α = 0.08. Ar kintamojo X4 vidurkis statistiškai reikšmingai skiriasi nuo 5.0?
wilcox.test(TESTAS_N$X4, mu=5)





######################################################################################################################################
#  6 uzd:
#  - Pagal imties X4 duomenis apskaičiuokite 0.1, 0.5, 0.75 kvantilių taškinius įverčius.
#  - Apskaičiuokite 0.1, 0.5, 0.75 kvantilių 90% asimetrinius dvipusius pasikliautinuosius intervalus.
#  - Parašykite išvadas.
######################################################################################################################################
#  - Pagal imties X4 duomenis apskaičiuokite 0.1, 0.5, 0.75 kvantilių taškinius įverčius.
x4_q1 <- quantile(TESTAS_N$X4, 0.10)
x4_q2 <- quantile(TESTAS_N$X4, 0.50)
x4_q3 <- quantile(TESTAS_N$X4, 0.75)
x4_q1
x4_q2
x4_q3
#  - Apskaičiuokite 0.1, 0.5, 0.75 kvantilių 90% asimetrinius dvipusius pasikliautinuosius intervalus.
x4_surikiuoti<-sort(TESTAS_N$X4)
x4_reiksmiuSK<-length(TESTAS_N$X4)

# qbinom(p, size, prob) - grazina indeksa, 
# su kuria sukaupta sekmes tikimybe pasiekia 'p'; 
# size - elemntu skaicius; 
# prob = a - tikimybe, kad elementas atsidurs zemiau a kvantilio
x4_q1ApatinisIndeksas<-qbinom(alpha/2, size=x4_reiksmiuSK, prob=0.1)
x4_q1virsutinisIndeksas<- qbinom(1 - alpha / 2, size = x4_reiksmiuSK, prob = 0.10) + 1
x4_q1ApatinisIndeksas <- max(1, x4_q1ApatinisIndeksas)
x4_q1virsutinisIndeksas<- min(x4_reiksmiuSK, x4_q1virsutinisIndeksas)

# PI - pasikliautinasis intervalas
x4_q1PIapatineRiba <- x4_surikiuoti[x4_q1ApatinisIndeksas]
x4_q1PIvirsutineRiba <- x4_surikiuoti[x4_q1virsutinisIndeksas]

x4_q2ApatinisIndeksas <- qbinom(alpha / 2, size = x4_reiksmiuSK, prob = 0.50)
x4_q2virsutinisIndeksas <- qbinom(1 - alpha / 2, size = x4_reiksmiuSK, prob = 0.50) + 1
x4_q2ApatinisIndeksas <- max(1, x4_q2ApatinisIndeksas)
x4_q2virsutinisIndeksas <- min(x4_reiksmiuSK, x4_q2virsutinisIndeksas)
x4_q2PIapatineRiba <- x4_surikiuoti[x4_q2ApatinisIndeksas]
x4_q2PIvirsutineRiba <- x4_surikiuoti[x4_q2virsutinisIndeksas]

x4_q3ApatinisIndeksas <- qbinom(alpha / 2, size = x4_reiksmiuSK, prob = 0.75)
x4_q3virsutinisIndeksas <- qbinom(1 - alpha / 2, size = x4_reiksmiuSK, prob = 0.75) + 1
x4_q3ApatinisIndeksas <- max(1, x4_q3ApatinisIndeksas)
x4_q3virsutinisIndeksas <- min(x4_reiksmiuSK, x4_q3virsutinisIndeksas)
x4_q3PIapatineRiba <- x4_surikiuoti[x4_q3ApatinisIndeksas]
x4_q3PIvirsutineRiba <- x4_surikiuoti[x4_q3virsutinisIndeksas]





######################################################################################################################################
#  7 uzd:
#  - Pagal imties X1 duomenis patikrinkite hipotezes apie populiacijos vidurkį.
#  - H0: µ1 = 20 su Ha: µ1 ≠ 20, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai skiriasi nuo 20?
#  - H0: µ1 = 20 su Ha: µ1 < 20, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai mažesnis už 20?
#  - H0: µ1 = 20 su Ha: µ1 > 20, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai didesnis už 20?
#  - Parašykite išvadas apibendrindami visų trijų hipotezių rezultatus. Kokį kriterijų naudojote ir kodėl?
######################################################################################################################################
#  - Pagal imties X1 duomenis patikrinkite hipotezes apie populiacijos vidurkį.
shapiro.test(TESTAS_N$X1)

# grazina tikimybe, kad vidurkis (sprendziant is imties TESTAS_N$X1) yra ≠ mu, < mu ir > mu
#  - H0: µ1 = 20 su Ha: µ1 ≠ 20, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai skiriasi nuo 20?
t.test(TESTAS_N$X1, mu = 20, alternative = "two.sided")
#  - H0: µ1 = 20 su Ha: µ1 < 20, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai mažesnis už 20?
t.test(TESTAS_N$X1, mu = 20, alternative = "less")
#  - H0: µ1 = 20 su Ha: µ1 > 20, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai didesnis už 20?
t.test(TESTAS_N$X1, mu = 20, alternative = "greater")





######################################################################################################################################
#  8 uzd:
#  - Pagal dviejų priklausomų imčių X1 ir X2 duomenis patikrinkite hipotezes apie populiacijų vidurkius.
#  - H0: µ1 = µ2 su Ha: µ1 ≠ µ2, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai skiriasi nuo X2 vidurkio?
#  - H0: µ1 = µ2 su Ha: µ1 > µ2, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai didesnis už X2 vidurkį?
#  - H0: µ1 = µ2 su Ha: µ1 < µ2, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai mažesnis už X2 vidurkį?
#  - Parašykite išvadas apibendrindami visų trijų hipotezių rezultatus. Kokį kriterijų naudojote ir kodėl?
######################################################################################################################################
#  - Pagal dviejų priklausomų imčių X1 ir X2 duomenis patikrinkite hipotezes apie populiacijų vidurkius.
shapiro.test(TESTAS_N$X2)

# tikrina ar dvieju skirtingu duomenu vidurkis (sprendziant is ju imciu) yra ≠, < ir >
# paired - pasako ar priklausomi dydziai ar ne
#  - H0: µ1 = µ2 su Ha: µ1 ≠ µ2, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai skiriasi nuo X2 vidurkio?
t.test(TESTAS_N$X1, TESTAS_N$X2, paired = TRUE, alternative = "two.sided")
#  - H0: µ1 = µ2 su Ha: µ1 < µ2, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai mažesnis už X2 vidurkį?
t.test(TESTAS_N$X1, TESTAS_N$X2, paired = TRUE, alternative = "less")
#  - H0: µ1 = µ2 su Ha: µ1 > µ2, su α = 0.05. Ar kintamojo X1 vidurkis statistiškai reikšmingai didesnis už X2 vidurkį?
t.test(TESTAS_N$X1, TESTAS_N$X2, paired = TRUE, alternative = "greater")





######################################################################################################################################
#  9 uzd:
#  - Pagal dviejų nepriklausomų imčių duomenis (imtis X1 pagal kintamojo X10 kategorijas padalinama į dvi skirtingas imtis)
#    patikrinkite hipotezę apie dviejų populiacijų vidurkių lygybę, α=0.05.
#  - Parašykite išvadas. Kokį kriterijų naudojote ir kodėl?
######################################################################################################################################
x1_grupeA<-subset(TESTAS_N, X10 == 0)$X1# X1 reiksme, kuriu eilutese X10=0
x1_grupeB<-subset(TESTAS_N, X10 == 1)$X1
shapiro.test(x1_grupeA)
shapiro.test(x1_grupeB)
var.test(x1_grupeA, x1_grupeB)# dispersiju lygybe
t.test(x1_grupeA, x1_grupeB, paired = FALSE, var.equal = FALSE)# paired = FALSE, nes is 
#                                                                skirtingu eiluciu





######################################################################################################################################
#  10 uzd:
#  - Duota duomenų matrica PARDAVIMAI. Toliau dirbkite su matrica PARDAVIMAI_N iš kurios pašalintos eilutės
#    nuo (N*2+1000) iki (N*2+1500) ir nuo (N*2+3000) iki (N*2+4000) imtinai, čia N jūsų varianto numeris.
######################################################################################################################################
PARDAVIMAI<-read_sas("pardavimai.sas7bdat")
PARDAVIMAI_N <- PARDAVIMAI[-c((N * 2 + 1000):(N * 2 + 1500), 
                              (N * 2 + 3000):(N * 2 + 4000)), ]# ismetamos eilutes nuo
#                                                                (N * 2 + 1000) iki (N * 2 + 1500)
#                                                                ir nuo (N * 2 + 3000) iki (N * 2 + 4000)
#                                                                del to i c dedam





######################################################################################################################################
#  11 uzd:
#  - Patikrinkite hipotezę apie kintamojo SAVIKAINA normalumą.
#  - Patikrinkite hipotezę apie kintamojo REITINGAS normalumą.
#  - Patikrinkite hipotezę apie kintamojo PARDAVIMO_KAINA normalumą.
#  - Parašykite išvadas.
######################################################################################################################################
#  - Patikrinkite hipotezę apie kintamojo SAVIKAINA normalumą.
shapiro.test(PARDAVIMAI_N$savikaina)
#  - Patikrinkite hipotezę apie kintamojo REITINGAS normalumą.
shapiro.test(PARDAVIMAI_N$reitingas)
#  - Patikrinkite hipotezę apie kintamojo PARDAVIMO_KAINA normalumą.
shapiro.test(PARDAVIMAI_N$pardavimo_kaina)





######################################################################################################################################
#  12 uzd:
#  - Pagal dviejų nepriklausomų imčių duomenis (imtis PARDAVIMO_KAINA pagal kintamojo TIPAS kategorijas padalinama į 
#    dvi skirtingas imtis) patikrinkite hipotezę apie dviejų populiacijų vidurkių lygybę, α=0.05.
#  - Parašykite išvadas.
######################################################################################################################################
pk_grupeA <- subset(PARDAVIMAI_N, tipas == 1)$pardavimo_kaina
pk_grupeB <- subset(PARDAVIMAI_N, tipas == 2)$pardavimo_kaina
shapiro.test(pk_grupeA)
shapiro.test(pk_grupeB)
var.test(pk_grupeA, pk_grupeB)
t.test(pk_grupeA, pk_grupeB, paired = FALSE, var.equal = FALSE)





######################################################################################################################################
#  13 uzd:
#  - Duota duomenų matrica PARDAVIMAI2025. Toliau dirbkite su matrica PARDAVIMAI2025_N iš kurios pašalintos eilutės
#    nuo (N*2+1000) iki (N*2+1500) ir nuo (N*2+3000) iki (N*2+4000) imtinai, čia N jūsų varianto numeris.
#  - Pagal dviejų priklausomų imčių duomenis (REITINGO_POKYTIS_2024 ir REITINGO_POKYTIS_2023) patikrinkite hipotezę
#    apie dviejų populiacijų vidurkių lygybę, α=0.05.
#  - Parašykite išvadas. Kokią alternatyvią hipotezę tikslinga pasirinkti?
######################################################################################################################################
#  - Duota duomenų matrica PARDAVIMAI2025. Toliau dirbkite su matrica PARDAVIMAI2025_N iš kurios pašalintos eilutės
#    nuo (N*2+1000) iki (N*2+1500) ir nuo (N*2+3000) iki (N*2+4000) imtinai, čia N jūsų varianto numeris.
PARDAVIMAI2025 <- read.csv("pardavimai2025.csv")
PARDAVIMAI2025_N <- PARDAVIMAI2025[-c((N * 2 + 1000):(N * 2 + 1500), (N * 2 + 3000):(N * 2 + 4000)), ]
#  - Pagal dviejų priklausomų imčių duomenis (REITINGO_POKYTIS_2024 ir REITINGO_POKYTIS_2023) patikrinkite hipotezę
#    apie dviejų populiacijų vidurkių lygybę, α=0.05.
shapiro.test(PARDAVIMAI2025_N$reitingo_pokytis_2023)
shapiro.test(PARDAVIMAI2025_N$reitingo_pokytis_2024)
wilcox.test(PARDAVIMAI2025_N$reitingo_pokytis_2024, 
            PARDAVIMAI2025_N$reitingo_pokytis_2023, paired = TRUE)