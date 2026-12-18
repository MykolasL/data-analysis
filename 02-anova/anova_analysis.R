# ANOVA (dispersinė analizė) - statistinis metodas, kuris tikrina, ar 
# priklausomo kintamojo vidurkiai statistiškai reikšmingai skiriasi tarp 
# faktoriaus lygmenų
# install.packages(c("readr", "dplyr", "ggplot2", "multcompView", "rstatix", "car"))
library(readr)
library(dplyr)
library(ggplot2)
library(multcompView)
library(rstatix)
library(car)




######################################################################################################################################
#  1 uzd:
#  - Pagal savo variantą pasirinkite duomenų failą. Importuokite duomenų failą į R aplinką.
#  - Identifikuokite kategorinį kintamąjį bei atsitiktinius dydžius (priklausomus kintamuosius ANOVA analizei), kuriuos 
#    veikia faktorius (kategorinis kintamasis).
#  - Pateikite dažnių lentelę pagal faktoriaus A lygmenis. Ar duomenys subalansuoti? 
#    (Pastaba: kategorijas (faktoriaus lygmenis), kuriose yra nulinių ar vienetinių dažnių, pašalinkite.)
#  - Aprašykite juos (kategorinį kintamąjį ir priklausomus kintamuosius).
######################################################################################################################################
#  - Pagal savo variantą pasirinkite duomenų failą. Importuokite duomenų failą į R aplinką.
X19food_diet <- read_csv("19food_diet.csv")
######################################################################################################################################
#  - Identifikuokite kategorinį kintamąjį bei atsitiktinius dydžius (priklausomus kintamuosius ANOVA analizei), kuriuos
#    veikia faktorius (kategorinis kintamasis)
# kategorinis kintamasis - suskirsto stebėjimus į grupes. Jo galimos reikšmės vadinamos lygmenimis, o lygmenų skaičius žymimas I

# priklausomas kintamasis - skaičiais matuojamas rezultatas, kurio vidurkius lyginame tarp faktoriaus lygmenų
######################################################################################################################################
# factor() - pavercia stulpeli kategoriniu
######################################################################################################################################
str(X19food_diet)
X19food_diet$Diet_Type <- factor(X19food_diet$Diet_Type)
levels(X19food_diet$Diet_Type)
######################################################################################################################################
#  - Pateikite dažnių lentelę pagal faktoriaus A lygmenis. Ar duomenys subalansuoti? (Pastaba: kategorijas 
#    (faktoriaus lygmenis), kuriose yra nulinių ar vienetinių dažnių, pašalinkite.)
# subalansuoti duomenys - visų grupių dydžiai vienodi (n₁ = n₂ = n₃)

# atsparumas pažeidimams - kai grupių dydžiai vienodi, nedideli normalumo ir dispersijų lygybės pažeidimai ANOVA rezultatų beveik neiškraipo

# Prielaida - sąlyga, kuri turi būti tenkinama, kad ANOVA rezultatai būtų patikimi

# ANOVA prielaidos:
# nepriklausomumas - vieno žmogaus nuokrypis nesusijęs su kito žmogaus nuokrypiu
# vidurkis 0 - vidutiniskai, per daug matavimu, nuokrypiai aplink vidurki kompensuojasi
# normalumas - dauguma nuokrypių maži, dideli reti, ir jie išsidėstę simetriškai abiejose pusėse
# vienoda dispersija (σ²) - visose grupėse nuokrypių dydis panašus
######################################################################################################################################
dietType_dazniai <- table(X19food_diet$Diet_Type)
dietType_dazniai
######################################################################################################################################
#  - Aprašykite juos (kategorinį kintamąjį ir priklausomus kintamuosius).
# lygmens efektas (αᵢ) - kiek i-tosios grupės vidurkis nutolęs nuo bendro 
# vidurkio (αᵢ = Ȳᵢ − Ȳ)
######################################################################################################################################
# tapply(reikšmės, grupės, funkcija)
######################################################################################################################################
tapply(X19food_diet$Weight_Loss, X19food_diet$Diet_Type, mean)
tapply(X19food_diet$Weight_Loss, X19food_diet$Diet_Type, sd)
mean(X19food_diet$Weight_Loss)
tapply(X19food_diet$Energy_Level, X19food_diet$Diet_Type, mean)
tapply(X19food_diet$Energy_Level, X19food_diet$Diet_Type, sd)
mean(X19food_diet$Energy_Level) 
######################################################################################################################################





######################################################################################################################################
#  2 uzd:
#  - Patikrinkite hipotezes apie faktoriaus A poveikį atsitiktinio dydžio Y vidurkiui.
#  - Pagal lentelės duomenis apskaičiuokite faktoriaus A poveikio Y vidurkiui stiprumo laipsnį išreikštą procentais.
#  - Parašykite išvadas.
######################################################################################################################################
#  - Patikrinkite hipotezes apie faktoriaus A poveikį atsitiktinio dydžio Y vidurkiui.
# H0: visų dietų Energy_Level vidurkiai lygūs; HA: bent dviejų skiriasi; 
# α = 0.05

# pilnoji sklaida - kiek visos reikšmės išsibarsčiusios apie bendrą vidurkį

# paaiškinta dalis - jei kiekvieną reikšmę pakeistume jos grupės vidurkiu, liktų tik 
# skirtumai tarp grupių; ši sklaida „paaiškinta” tuo, kuriai grupei stebėjimas priklauso

# nepaaiškinta dalis - skirtumai tarp reikšmių toje pačioje grupėje; faktorius jų paaiškinti
# negali, nes grupės viduje faktoriaus lygmuo visiems vienodas

# ANOVA modelis - yᵢⱼ = β₀ + αᵢ + eᵢⱼ = βᵢ + eᵢⱼ, kiekviena stebejima isskaido i
# bendra vidurki(β₀) + grupes efekta(αᵢ) + paklaida(eᵢⱼ) ir palygina, ar grupiu efektai paaiskina daugiau 
# sklaidos nei atsitiktines paklaidos (H0: visi grupiu efektai = 0)

# β₀ - bendras vidurkis

# βᵢ - i-tosios grupes vidurkis

# αᵢ - i-tosios grupės efektas, t. y. kiek tos grupės vidurkis nutolęs nuo bendro vidurkio
# (αᵢ = βᵢ − β₀)

# stebėjimas (yᵢⱼ) - j-tasis stebėjimas i-tojoje grupėje(konkreti reiksme is duomenu)

# paklaida (eᵢⱼ) - stebėjimo nuokrypis nuo savo grupės vidurkio

# paklaidų prielaida - paklaidos nepriklausomos ir pasiskirsčiusios normaliai
# su vidurkiu 0 ir vienoda dispersija σ², žymima eᵢⱼ ~ N(0, σ²)
######################################################################################################################################
# Energy_Level ~ Diet_Type: Energy_Level priklauso nuo Diet_Type

# aov - sukuria ANOVA modelį
######################################################################################################################################
# Df (laisves laipsniai) - kiek reiksmiu gali laisvai keistis skaiciuojant; faktoriaus eiluteje 
# Df = I - 1, paklaidu eiluteje Df = N - I (N - eiluciu skaicius)

# Sum Sq (kvadratu suma) - nuokrypiu nuo vidurkio kvadratu suma; 
# faktoriaus eiluteje SSA = ∑(grupes dydis * (grupes vidurkis - bendras vidurkis)^2), 
# paklaidu eiluteje SSE = suma((reiksme - jos grupes vidurkis)^2) (SSA - faktoriaus kvadratu suma, 
# SSE - paklaidu kvadratu suma)

# Mean Sq - dispersija; Mean Sq = Sum Sq / Df; 
# faktoriaus eiluteje MSA = SSA / (I - 1), 
# paklaidu eiluteje MSE = SSE / (N - I) 
# (MSA - faktoriaus dispersija, MSE - paklaidu dispersija)

# F value (Fiserio statistika) - dvieju dispersiju santykis; F = MSA / MSE, parodo, kiek kartų grupių vidurkiai skiriasi, nei skiriasi 
# stebėjimai tos pačios grupės viduje

# Pr(>F) (p reiksme) - tikimybe gauti toki ar didesni F, jei H0 teisinga; p < 0.05 -> H0 atmetame 
# (H0 - visu grupiu vidurkiai lygus)
######################################################################################################################################
energyLevel_anovaModelis <- aov(Energy_Level ~ Diet_Type, data = X19food_diet)
summary(energyLevel_anovaModelis)
######################################################################################################################################
#  - Pagal lentelės duomenis apskaičiuokite faktoriaus A poveikio Y vidurkiui stiprumo laipsnį (eta kvadratas(η²)) išreikštą procentais.
# eta kvadratas (η²) - kokią visos sklaidos dalį paaiškina faktorius; η² = (SSA / SST)*100, reikšmė nuo 0 iki 1

# η² = 1 - visa sklaida yra tarp grupių, o grupių viduje sklaidos nėra (SSE = 0)

# η² = 0 - grupių vidurkiai lygūs, visa sklaida yra grupių viduje (SSA = 0)

# orientacinis vertinimas - apie 0.01 silpnas, apie 0.06 vidutinis, 0.14 ir daugiau stiprus poveikis
######################################################################################################################################
# padarom, kad butu galima is lenteles paimti atskiras reiksmes
######################################################################################################################################
energyLevel_anovaLentele <- anova(energyLevel_anovaModelis)
energyLevel_faktoriausKvadratuSuma <- energyLevel_anovaLentele["Diet_Type", "Sum Sq"]
energyLevel_paklaiduKvadratuSuma <- energyLevel_anovaLentele["Residuals", "Sum Sq"]
energyLevel_pilnojiKvadratuSuma <- energyLevel_faktoriausKvadratuSuma + energyLevel_paklaiduKvadratuSuma
energyLevel_etaKvadratas <- (energyLevel_faktoriausKvadratuSuma / energyLevel_pilnojiKvadratuSuma)*100
######################################################################################################################################





######################################################################################################################################
#  3 uzd:
#  - Apskaičiuokite grupių Yi vidurkių taškinius įverčius.
#  - Apskaičiuokite grupių Yi vidurkių pasikliautinuosius intervalus.
#  - Parašykite išvadas.
######################################################################################################################################
#  - Apskaičiuokite grupių Yi vidurkių taškinius įverčius.
# [duomenys] %>% [funcija] - perduoda duomenis i funcija

# summarise - i lentele sudeda
######################################################################################################################################
energyLevel_grupiuStatistika <- X19food_diet %>%
  group_by(Diet_Type) %>%
  summarise(reiksmiuSK = n(),
            vidurkis = mean(Energy_Level),
            stNuokrypis = sd(Energy_Level))
energyLevel_grupiuStatistika
######################################################################################################################################
#  - Apskaičiuokite grupių Yi vidurkių pasikliautinuosius intervalus.
# PI - Pasikliautinasis intervalas

# standartinePaklaida - vidurkio ivercio tikslumas

# PI persidengimas - kai grupių PI stipriai persidengia, tai rodo, kad vidurkiai gali būti vienodi
######################################################################################################################################
# mutate - prideda prie lenteles naujus stulpelius

# qt - grazina stjudento skirstinio kvatili, pagal nurodytus parametrus (0.975 cia 0.95, nes 1-0.975 = 0.25, tai is abieju pusiu intervalo atemus gausim 0.95)
######################################################################################################################################
energyLevel_grupiuStatistika <- energyLevel_grupiuStatistika %>%
  mutate(standartinePaklaida = stNuokrypis / sqrt(reiksmiuSK),
         stjudentoKvantilis = qt(0.975, df = reiksmiuSK - 1),
         vidurkio_apatineRiba = vidurkis - stjudentoKvantilis * standartinePaklaida,
         vidurkio_virsutineRiba = vidurkis + stjudentoKvantilis * standartinePaklaida)
energyLevel_grupiuStatistika
######################################################################################################################################





######################################################################################################################################
#  4 uzd:
#  - Nubraižykite atsitiktinio dydžio Y sąlyginių vidurkių ir jų pasikliautinųjų intervalų priklausomybės nuo faktoriaus A lygmenų grafiką.
#  - Kiekvienam faktoriaus A lygmeniui nubraižykite atsitiktinio dydžio Y stačiakampę diagramą.
#  - Parašykite išvadas.
######################################################################################################################################
#  - Nubraižykite atsitiktinio dydžio Y sąlyginių vidurkių ir jų pasikliautinųjų intervalų priklausomybės nuo faktoriaus A lygmenų grafiką.
# geom_point() - nupiešia tašką kiekvienai eilutei, t. y. kiekvienos dietos vidurkį

# geom_errorbar - nupiešia vertikalų brūkšnį nuo ymin iki ymax
######################################################################################################################################
ggplot(energyLevel_grupiuStatistika, aes(x = Diet_Type, y = vidurkis)) +
  geom_point() +
  geom_errorbar(aes(ymin = vidurkio_apatineRiba, ymax = vidurkio_virsutineRiba), width = 0.15) +
  labs(title = "Energy_Level vidurkiai ir 95% pasikliautinieji intervalai",
       x = "Dietos tipas", y = "Energy_Level vidurkis")
######################################################################################################################################
#  - Kiekvienam faktoriaus A lygmeniui nubraižykite atsitiktinio dydžio Y stačiakampę diagramą.
# tarpkvartilinis plotis (IQR) - IQR = Q3 − Q1 (Q1 - pirmasis kvartilis, Q3 - trečiasis kvartilis)

# stačiakampė diagrama - dėžutė rodo Q1ir Q3 ribas, linija dėžutės viduje rodo medianą, 
# o ūsai siekia iki tolimiausių reikšmių, nutolusių ne daugiau nei 1.5 · IQR nuo dėžutės

# išskirtis - reikšmė už ūsų ribų; grafike ji pažymima atskiru tašku
######################################################################################################################################
# geom_boxplot() - nupiešia po vieną stačiakampę diagramą kiekvienai x ašies grupei
######################################################################################################################################
ggplot(X19food_diet, aes(x = Diet_Type, y = Energy_Level)) + geom_boxplot() + 
  labs(title = "Energy_Level staciakampes diagramos pagal dieta", x = "Dietos tipas", y = "Energy_Level")
######################################################################################################################################





######################################################################################################################################
#  5 uzd:
#  - Panaudokite Scheffe arba Tjukio daugialypio palyginimo metodą.
#  - Sugrupuokite faktoriaus A lygmenis į homogenines grupes (jei tai galima padaryti).
######################################################################################################################################
#  - Panaudokite Scheffe arba Tjukio daugialypio palyginimo metodą.
# I rūšies klaida - teisingos H0 atmetimas; jos tikimybė yra α

# daugkartinis (post-hoc) palyginimas - po ANOVA atliekamas porinis grupių vidurkių palyginimas, kuris parodo, kurios konkrečiai grupės skiriasi

# Tukey HSD - post-hoc metodas, naudojamas, kai ANOVA prielaidos (ypač dispersijų lygybė) galioja
######################################################################################################################################
# diff - dviejų grupių vidurkių skirtumas

# lwr, upr - 95 % pasikliautinojo intervalo apatinė ir viršutinė ribos

# p adj - koreguota tikimybė gauti tokį ar dar didesnį dviejų grupių vidurkių skirtumą, jei tų dviejų 
# grupių vidurkiai iš tikrųjų lygūs (H0: μ₁ = μ₂); diff reikšmingas, jei p adj < 0.05
# koreguotas, nes kiekvienas palyginimas turi α klaidos tikimybe
######################################################################################################################################
energyLevel_tukeyRezultatai <- TukeyHSD(energyLevel_anovaModelis, "Diet_Type", conf.level = 0.95)
energyLevel_tukeyRezultatai
######################################################################################################################################
#  - Sugrupuokite faktoriaus A lygmenis į homogenines grupes (jei tai galima padaryti).
# homogeniškumo grupė - faktoriaus lygmenys, kurių vidurkiai tarpusavyje statistiškai reikšmingai nesiskiria
# Vidurkiai statistiškai reikšmingai nesiskiria - skirtumas tarp vidurkių per mažas, palyginti su atsitiktiniu svyravimu, kad galėtume 
# tvirtinti, jog skirtumas tarp vidurkiu tikras

# raidžių žymėjimas - lygmenys su bent viena bendra raide priklauso tai pačiai homogeniškumo grupei
######################################################################################################################################
# multcompLetters4(modelis, tukey_rezultatai) - perskaito Tukey p adj reikšmes ir kiekvienam lygmeniui priskiria raidę. Lygmenys, 
# kurie reikšmingai nesiskiria, gauna tą pačią raidę.
######################################################################################################################################
energyLevel_homogeninesGrupes <- multcompLetters4(energyLevel_anovaModelis, energyLevel_tukeyRezultatai)
energyLevel_homogeninesGrupes
######################################################################################################################################





######################################################################################################################################
#  6 uzd:
#  - Patikrinkite visas dispersinės analizės modelio prielaidas: normalumas (ar duomenys normalieji visose grupėse? Jei duomenų per mažai: 
#    ar paklaidos turi normalųjį skirstinį?).
#  - Patikrinkite visas dispersinės analizės modelio prielaidas: dispersijų lygybė (ar populiacijų dispersijos vienodos visose grupėse?).
#  - Patikrinkite visas dispersinės analizės modelio prielaidas: nepriklausomumas.
#  - Pakomentuokite kiekvieną, parašykite pagrįstas išvadas apie duomenų tinkamumą dispersinei analizei (Fišerio).
######################################################################################################################################
#  - Patikrinkite visas dispersinės analizės modelio prielaidas: normalumas (ar duomenys normalieji visose grupėse? Jei duomenų per mažai: ar paklaidos turi normalųjį skirstinį?).
energyLevel_paklaidos <- residuals(energyLevel_anovaModelis)
qqnorm(energyLevel_paklaidos, main = "ANOVA modelio paklaidu Q-Q grafikas")
qqline(energyLevel_paklaidos, col = "red")
energyLevel_grupiuNormalumas <- X19food_diet %>%
  group_by(Diet_Type) %>%
  shapiro_test(Energy_Level)
energyLevel_grupiuNormalumas
######################################################################################################################################
#  - Patikrinkite visas dispersinės analizės modelio prielaidas: dispersijų lygybė (ar populiacijų dispersijos vienodos visose grupėse?).
# Levene testas - tai ANOVA, atlikta su reikšmių atstumais nuo savo grupės medianos; jis mažiau jautrus normalumo pažeidimams, 
# todėl rekomenduojamas praktikoje

# Bartlett testas - dispersijų lygybės testas, tinkamas tik tada, kai duomenys normalūs; jei normalumas pažeistas, 
# jis gali klaidingai rodyti dispersijų skirtumą
######################################################################################################################################
# * - rodo, kad p yra tarp 0.01 ir 0.05

# K^2 - kiek mazdaug skiriasi grupiu dispersijos
######################################################################################################################################
leveneTest(Energy_Level ~ Diet_Type, data = X19food_diet)
bartlett.test(Energy_Level ~ Diet_Type, data = X19food_diet)
######################################################################################################################################
#  - Patikrinkite visas dispersinės analizės modelio prielaidas: nepriklausomumas.
# nepriklausomumo prielaida - vieno stebėjimo reikšmė nesusijusi su kito stebėjimo reikšme
######################################################################################################################################

######################################################################################################################################
# Welch ANOVA (oneway.test) - vidurkių lygybės testas, kuris nereikalauja dispersijų lygybės ir 
# leidžia skirtingus grupių dydžius
######################################################################################################################################
# F - santykis: sklaida tarp grupių / sklaida grupių viduje; gali būti nuo 0 iki 
# begalybės, ir kuo didesnis F, tuo labiau grupių vidurkiai skiriasi

# num df - faktoriaus laisvės laipsniai

# denom df - paklaidų laisvės laipsniai; jie trupmeniniai, nes koreguojami pagal
# nevienodas dispersijas
######################################################################################################################################
energyLevel_welchAnova <- oneway.test(Energy_Level ~ Diet_Type, data = X19food_diet, var.equal = FALSE)
energyLevel_welchAnova
######################################################################################################################################





######################################################################################################################################
#  7 uzd:
#  - Pagal savo variantą pasirinkite ir importuokite duomenų failo finance_dataset.csv eilutes (stebėjimus) į R aplinką.
######################################################################################################################################
#  - Pagal savo variantą pasirinkite ir importuokite duomenų failo finance_dataset.csv eilutes (stebėjimus) į R aplinką.
finance_dataset <- read_csv("finance_dataset.csv")
finance_dataset19 <- finance_dataset[9001:9500, ]
######################################################################################################################################





######################################################################################################################################
#  8 uzd:
#  - Aprašykite nagrinėjamus kintamuosius (Y, faktorius A ir B), jų matavimo skales.
#  - Pateikite dažnių lentelę pagal faktorių A ir B lygmenis. Pakomentuokite. (Pastaba: kategorijas (faktoriaus lygmenis), kuriose yra nulinių ar vienetinių dažnių, pašalinkite.)
#  - Ar duomenys subalansuoti? Kokią R procedūrą naudosite dispersinei dvifaktorinei analizei su fiksuotais faktoriais atlikti? Atsakymus pagrįskite.
######################################################################################################################################
#  - Aprašykite nagrinėjamus kintamuosius (Y, faktorius A ir B), jų matavimo skales.
finance_dataset19$Credit_Rating <- factor(finance_dataset19$Credit_Rating)
finance_dataset19$Tax_Regime <- factor(finance_dataset19$Tax_Regime)
levels(finance_dataset19$Credit_Rating)
levels(finance_dataset19$Tax_Regime)
######################################################################################################################################
#  - Pateikite dažnių lentelę pagal faktorių A ir B lygmenis. Pakomentuokite. (Pastaba: kategorijas (faktoriaus lygmenis), 
#    kuriose yra nulinių ar vienetinių dažnių, pašalinkite)
# Jei reiktu salinti:
# finance_dataset19_tinkamiCredit_Rating <- names(table(finance_dataset19$Credit_Rating)[table(finance_dataset19$Credit_Rating) >= 2])
# finance_dataset19 <- finance_dataset19 %>% filter(Credit_Rating %in% finance_dataset19_tinkamiCredit_Rating) %>% droplevels()

creditRating_taxRegime_dazniai <- table(finance_dataset19$Credit_Rating, finance_dataset19$Tax_Regime)
creditRating_taxRegime_dazniai
######################################################################################################################################
#  - Ar duomenys subalansuoti? Kokią R procedūrą naudosite dispersinei dvifaktorinei analizei su fiksuotais faktoriais atlikti? Atsakymus pagrįskite

# faktoriaus nuokrypių kvadratų suma - faktoriaus lygmenų vidurkių nuokrypių nuo bendro vidurkio kvadratų suma, 
# padauginta iš grupių dydžių; rodo, kiek sklaidos paaiškina faktorius

# nuosekli (I tipo) faktoriaus nuokrypių kvadratų suma - faktoriaus nuokrypių kvadratų suma, skaičiuojama atsižvelgiant tik į formulėje 
# prieš jį esančius faktorius: pirmas faktorius gauna visą sklaidą, kurią gali paaiškinti (ir dalį, bendrą su kitu faktoriumi), o kitas 
# gauna tik tą sklaidą, kurios ankstesnis faktorius dar nepaaiškino; rezultatas priklauso nuo faktorių eilės formulėje

# subalansuoti duomenys - faktoriai vienas nuo kito nepriklausomi, todėl faktorių nuokrypių kvadratų sumos nuo eilės nepriklauso

# nesubalansuoti duomenys - dėl nevienodų grupių dydžių faktoriai „persidengia”, todėl aov() faktorių nuokrypių kvadratų sumos
# priklauso nuo eilės formulėje

# (III tipo) faktoriaus nuokrypių kvadratų suma - faktoriaus nuokrypių kvadratų suma, skaičiuojama taip, lyg faktorius būtų įtrauktas
# į modelį paskutinis, t. y. atsižvelgiant į visus kitus efektus, įskaitant sąveiką; bendra faktorių sklaidos dalis nepriskiriama nė 
# vienam faktoriui, todėl rezultatas nuo eilės nepriklauso, o nesubalansuotuose duomenyse visos nuokrypių kvadratų sumos
# kartu nebesusideda į pilnąją nuokrypių kvadratų sumą
######################################################################################################################################
summary(aov(Debt_to_Equity ~ Credit_Rating + Tax_Regime, data = finance_dataset19))
summary(aov(Debt_to_Equity ~ Tax_Regime + Credit_Rating, data = finance_dataset19))
######################################################################################################################################





######################################################################################################################################
#  9 uzd:
#  - Patikrinkite hipotezes apie faktorių A ir B bei jų sąveikos poveikį atsitiktinio dydžio Y vidurkiui.
#  - Pagal lentelės duomenis apskaičiuokite faktorių A, B ir jų sąveikos poveikio Y vidurkiui stiprumo laipsnį išreikštą procentais.
#  - Parašykite išvadas.
######################################################################################################################################
#  - Patikrinkite hipotezes apie faktorių A ir B bei jų sąveikos poveikį atsitiktinio dydžio Y vidurkiui.
# dvifaktorės ANOVA modelis - yᵢⱼₖ = β₀ + αᵢ + γⱼ + (αγ)ᵢⱼ + eᵢⱼₖ, t. y
# stebėjimas = bendras vidurkis + pirmojo faktoriaus efektas + antrojo faktoriaus efektas + sąveikos efektas + paklaida

# yᵢⱼₖ - k-tasis stebėjimas grupėje, kurią sudaro i-tasis pirmojo faktoriaus ir j-tasis antrojo faktoriaus lygmuo

# γⱼ - antrojo faktoriaus j-tojo lygmens efektas, t. y. kiek to lygmens vidurkis nutolęs nuo bendro vidurkio

# sąveika - vieno faktoriaus poveikis priklauso nuo to, koks yra kito faktoriaus lygmuo

# sąveikos efektas ((αγ)ᵢⱼ) - kiek grupės vidurkis skiriasi nuo to, ką numatytų bendras vidurkis ir abiejų faktorių efektai kartu; 
# jei sąveikos nėra, visi (αγ)ᵢⱼ = 0

# sąveikos nėra - linijos lygiagrečios arba beveik lygiagrečios, t. y. skiriasi tik aukščiu

# sąveika yra - linijos nelygiagrečios, kertasi arba atstumas tarp jų kinta

# svarbu - vizualią išvadą visada turi patvirtinti sąveikos F testas
######################################################################################################################################
# options(contrasts = c("contr.sum", "contr.poly")) - nustato, kaip faktorių lygmenys verčiami skaičiais modelyje

# lm() (linear model) - sudaro tiesinį modelį: randa tokias modelio parametrų reikšmes, kad paklaidų nuokrypių kvadratų suma būtų mažiausia

# Anova() - apskaičiuoja ANOVA lentelę su III tipo nuokrypių kvadratų sumomis

# interaction.plot() - bazinė R funkcija sąveikos grafikui:
# x.factor - faktorius x ašyje;
# trace.factor - faktorius, kurio kiekvienam lygmeniui piešiama atskira linija;
# response - kintamasis, kurio vidurkiai rodomi y ašyje;
# type = "b" - piešia ir taškus, ir linijas („both”);
# pch = 19 - taškų forma (užpildyti apskritimai);
# trace.label - legendos pavadinimas
######################################################################################################################################
# F kiekvienam efektui - efekto nuokrypių kvadratų vidurkis / paklaidų nuokrypių kvadratų vidurkis
######################################################################################################################################
options(contrasts = c("contr.sum", "contr.poly"))
debtToEquity_anovaModelis <- lm(Debt_to_Equity ~ Credit_Rating * Tax_Regime, 
                                data = finance_dataset19)
debtToEquity_anovaLentele <- Anova(debtToEquity_anovaModelis, type = 3)
debtToEquity_anovaLentele
interaction.plot(x.factor = finance_dataset19$Credit_Rating,
                 trace.factor = finance_dataset19$Tax_Regime,
                 response = finance_dataset19$Debt_to_Equity,
                 type = "b", pch = 19,
                 xlab = "Kredito reitingas", ylab = "Debt_to_Equity vidurkis",
                 trace.label = "Mokesciu rezimas")
######################################################################################################################################
#  - Pagal lentelės duomenis apskaičiuokite faktorių A, B ir jų sąveikos poveikio Y vidurkiui stiprumo laipsnį išreikštą procentais.
# pilnoji nuokrypių kvadratų suma (SSp) - visų reikšmių nuokrypių nuo bendro vidurkio kvadratų suma; SSp = Σ(yᵢⱼₖ − ȳ)²

# pusiau dalinis eta kvadratas (semipartial η²) - efekto nuokrypių kvadratų suma, padalinta iš pilnosios nuokrypių kvadratų sumos; 
# rodo, kokią visos sklaidos dalį (%) paaiškina tas efektas

# dalinis eta kvadratas (partial η²) - efekto nuokrypių kvadratų suma, padalinta iš tos pačios sumos plius paklaidų
# nuokrypių kvadratų sumos; rodo efekto poveikį, eliminuojant kitų efektų įtaką

# determinacijos koeficientas (R²) - kokią pilnosios sklaidos dalį paaiškina visas modelis (abu faktoriai ir sąveika kartu); 
# R² = 1 − SSe / SSp (SSe - paklaidų nuokrypių kvadratų suma, SSp - pilnoji nuokrypių kvadratų suma)

# pataisytas R² (adjusted R²) - R², sumažintas už kiekvieną modelio parametrą

# kuo skiriasi (R²; adjusted R²) - R² visada padidėja pridėjus naują faktorių, net jei šis nenaudingas, o pataisytas R²
# padidėja tik tada, kai faktorius tikrai pagerina modelį
######################################################################################################################################
debtToEquity_creditRatingKvadratuSuma <- debtToEquity_anovaLentele["Credit_Rating", "Sum Sq"]
debtToEquity_taxRegimeKvadratuSuma <- debtToEquity_anovaLentele["Tax_Regime", "Sum Sq"]
debtToEquity_saveikosKvadratuSuma <- debtToEquity_anovaLentele["Credit_Rating:Tax_Regime", "Sum Sq"]
debtToEquity_paklaiduKvadratuSuma <- debtToEquity_anovaLentele["Residuals", "Sum Sq"]
debtToEquity_pilnojiKvadratuSuma <- sum((finance_dataset19$Debt_to_Equity - 
                                           mean(finance_dataset19$Debt_to_Equity))^2)
debtToEquity_creditRatingKvadratuSuma / debtToEquity_pilnojiKvadratuSuma * 100
debtToEquity_taxRegimeKvadratuSuma / debtToEquity_pilnojiKvadratuSuma * 100
debtToEquity_saveikosKvadratuSuma / debtToEquity_pilnojiKvadratuSuma * 100
debtToEquity_creditRatingKvadratuSuma / (debtToEquity_creditRatingKvadratuSuma + debtToEquity_paklaiduKvadratuSuma) * 100
debtToEquity_taxRegimeKvadratuSuma / (debtToEquity_taxRegimeKvadratuSuma + debtToEquity_paklaiduKvadratuSuma) * 100
debtToEquity_saveikosKvadratuSuma / (debtToEquity_saveikosKvadratuSuma + debtToEquity_paklaiduKvadratuSuma) * 100
summary(debtToEquity_anovaModelis)$r.squared
summary(debtToEquity_anovaModelis)$adj.r.squared
######################################################################################################################################





######################################################################################################################################
#  10 uzd:
#  - Apskaičiuokite grupių Yij vidurkių taškinius įverčius.
#  - Apskaičiuokite grupių Yij vidurkių pasikliautinuosius intervalus.
#  - Parašykite išvadas.
######################################################################################################################################
#  - Apskaičiuokite grupių Yij vidurkių taškinius įverčius.
debtToEquity_grupiuStatistika <- finance_dataset19 %>%
  group_by(Credit_Rating, Tax_Regime) %>%
  summarise(reiksmiuSK = n(),
            vidurkis = mean(Debt_to_Equity),
            stNuokrypis = sd(Debt_to_Equity),
            .groups = "drop")
debtToEquity_grupiuStatistika
######################################################################################################################################
#  - Apskaičiuokite grupių Yij vidurkių pasikliautinuosius intervalus.
debtToEquity_grupiuStatistika <- debtToEquity_grupiuStatistika %>%
  mutate(standartinePaklaida = stNuokrypis / sqrt(reiksmiuSK),
         stjudentoKvantilis = qt(0.975, df = reiksmiuSK - 1),
         vidurkio_virsutineRiba = vidurkis + stjudentoKvantilis * standartinePaklaida,
         vidurkio_apatineRiba = vidurkis - stjudentoKvantilis * standartinePaklaida)
print(debtToEquity_grupiuStatistika, width = Inf)
######################################################################################################################################





######################################################################################################################################
#  11 uzd:
#  - Nubraižykite atsitiktinio dydžio Y sąlyginių vidurkių ir jų pasikliautinųjų intervalų priklausomybės nuo faktoriaus A 
#    lygmenų grafiką.
#  - Kiekvienam faktoriaus A lygmeniui nubraižykite atsitiktinio dydžio Y stačiakampę diagramą.
#  - Parašykite išvadas.
######################################################################################################################################
#  - Nubraižykite atsitiktinio dydžio Y sąlyginių vidurkių ir jų pasikliautinųjų intervalų priklausomybės nuo faktoriaus A 
#    lygmenų grafiką.
debtToEquity_creditRatingStatistika <- finance_dataset19 %>%
  group_by(Credit_Rating) %>%
  summarise(reiksmiuSK = n(),
            vidurkis = mean(Debt_to_Equity),
            stNuokrypis = sd(Debt_to_Equity)) %>%
  mutate(standartinePaklaida = stNuokrypis / sqrt(reiksmiuSK),
         stjudentoKvantilis = qt(0.975, df = reiksmiuSK - 1),
         vidurkio_apatineRiba = vidurkis - stjudentoKvantilis * standartinePaklaida,
         vidurkio_virsutineRiba = vidurkis + stjudentoKvantilis * standartinePaklaida)
print(debtToEquity_creditRatingStatistika, width = Inf)
ggplot(debtToEquity_creditRatingStatistika, aes(x = Credit_Rating, y = vidurkis)) +
  geom_point() +
  geom_errorbar(aes(ymin = vidurkio_apatineRiba, ymax = vidurkio_virsutineRiba), width = 0.15) +
  labs(title = "Debt_to_Equity vidurkiai ir 95% pasikliautinieji intervalai",
       x = "Kredito reitingas", y = "Debt_to_Equity vidurkis")
######################################################################################################################################
#  - Kiekvienam faktoriaus A lygmeniui nubraižykite atsitiktinio dydžio Y stačiakampę diagramą.
ggplot(finance_dataset19, aes(x = Credit_Rating, y = Debt_to_Equity)) +
  geom_boxplot() +
  labs(title = "Debt_to_Equity staciakampes diagramos pagal kredito reitinga",
       x = "Kredito reitingas", y = "Debt_to_Equity")
######################################################################################################################################





######################################################################################################################################
#  12 uzd:
#  - Panaudoję Scheffe, Tjukio (ar kitą, tinkantį dispersijų nelygybės atveju) daugialypio palyginimo metodą sugrupuokite faktoriaus
#    A lygmenis į homogenines grupes.
#  - Parašykite išvadas.
######################################################################################################################################
#  - Panaudoję Scheffe, Tjukio (ar kitą, tinkantį dispersijų nelygybės atveju) daugialypio palyginimo metodą sugrupuokite faktoriaus
#    A lygmenis į homogenines grupes.
# Games–Howell testas - post-hoc metodas vidurkių poroms palyginti, kai grupių dispersijos nelygios ir (arba) grupių dydžiai skiriasi
######################################################################################################################################
# estimate - vidurkių skirtumas (group2 − group1);

# conf.low, conf.high - 95 % PI skirtumui;

# p.adj - koreguota p reikšmė;

# p.adj.signif - žvaigždutės, ns reiškia „nereikšminga”
######################################################################################################################################
leveneTest(Debt_to_Equity ~ Credit_Rating * Tax_Regime, data = finance_dataset19)
debtToEquity_gamesHowell <- finance_dataset19 %>%
  games_howell_test(Debt_to_Equity ~ Credit_Rating)
debtToEquity_gamesHowell
######################################################################################################################################





######################################################################################################################################
#  13 uzd:
#  - Patikrinkite visas dispersinės analizės modelio prielaidas: normalumas (ar duomenys normalieji visose grupėse?
#    Jei duomenų per mažai: ar paklaidos turi normalųjį skirstinį?).
#  - Patikrinkite visas dispersinės analizės modelio prielaidas: dispersijų lygybė (ar populiacijų dispersijos vienodos visose grupėse?).
#  - Patikrinkite visas dispersinės analizės modelio prielaidas: nepriklausomumas.
#  - Pakomentuokite kiekvieną, parašykite pagrįstas išvadas apie duomenų tinkamumą analizei.
######################################################################################################################################
#  - Patikrinkite visas dispersinės analizės modelio prielaidas: normalumas (ar duomenys normalieji visose grupėse?
#    Jei duomenų per mažai: ar paklaidos turi normalųjį skirstinį?).
# normalumo tikrinimo būdai - jei grupėse pakanka stebėjimų, tikrinama kiekviena grupė atskirai; jei grupės mažos, tikrinamos
# visos modelio paklaidos kartu
######################################################################################################################################
debtToEquity_paklaidos <- residuals(debtToEquity_anovaModelis)
shapiro.test(debtToEquity_paklaidos)
qqnorm(debtToEquity_paklaidos, main = "Dvifaktores ANOVA modelio paklaidu Q-Q grafikas")
qqline(debtToEquity_paklaidos, col = "red")
debtToEquity_grupiuNormalumas <- finance_dataset19 %>%
  group_by(Credit_Rating, Tax_Regime) %>%
  shapiro_test(Debt_to_Equity)
print(debtToEquity_grupiuNormalumas, width = Inf)



######################################################################################################################################
#  - Patikrinkite visas dispersinės analizės modelio prielaidas: dispersijų lygybė (ar populiacijų dispersijos vienodos visose grupėse?).
# leveneTest - tikrina ar grupiu dispersija vienoda, tinka ir nenormaliesiems duomenims; 
# Credit_Rating * Tax_Regime(grupes yra siu faktoriu kombinacijos); 
# Debt_to_Equity - kieno sklaida grupese tikrinam ir lyginam

# center = mean - atstumai skaiciuojami nuo vidurkio

# grazina F kritine reiksme, jei (leveneTest F)>(kritine F) => H0 atmetam
######################################################################################################################################
# F - kiek kartų skirtumai tarp grupių sklaidų didesni už atsitiktinius svyravimus
######################################################################################################################################
leveneTest(Debt_to_Equity ~ Credit_Rating * Tax_Regime, data = finance_dataset19, center = mean)
qf(0.95, df1 = 8, df2 = 491)
######################################################################################################################################





######################################################################################################################################
#  14 uzd:
#  - Pagal savo varianto numerį pasirinkite priklausomą kintamąjį ir identifikuokite problemą-situaciją.
#  - Remiantis duomenimis, patikrinkite ar rūšiavimo metodas turi reikšmingos įtakos priklausomo kintamojo rezultatui.
#  - Ar galime teigti, kad kuris nors metodas statistiškai reikšmingai pagerina rūšiavimo rezultatus (ar skiriasi priklausomo kintamojo vidurkis pagal metodą)?
#  - Išvadas pagrįskite R procedūrų skaičiavimais.
#  - Patikrinkite blokuotųjų duomenų dispersinės analizės prielaidas, parašykite pagrįstas išvadas apie duomenų tinkamumą analizei.
######################################################################################################################################
#  - Pagal savo varianto numerį pasirinkite priklausomą kintamąjį ir identifikuokite problemą-situaciją.
# blokuotų duomenų ANOVA (repeated measures ANOVA) - ANOVA, kai tas pats objektas 
# (siuo atveju gyventojas) matuojamas prie visų faktoriaus lygmenų

# blokas - susietų matavimų rinkinys, čia visi vieno gyventojo matavimai; blokų skaičius lygus gyventojų skaičiui

# priklausomas kintamasis - skaičiais matuojamas rezultatas: tas pats objektas matuojamas kelis kartus, kiekvieną kartą kitomis
# sąlygomis, ir lyginami šių matavimų vidurkiai tarp sąlygų; jį atpažinsi taip: tai ne objekto numeris (bloko identifikatorius)
# ir ne sąlygos pavadinimas, o pats išmatuotas skaičius

# šiuo atveju priklausomas kintamasis: Metal_Recycled_kg, tai yra perdirbto metalo kiekis kilogramais, išmatuotas kiekvienam
# gyventojui (Subject) su kiekvienu rūšiavimo metodu (Method)

# faktorius - kategorinis kintamasis, kuris nurodo, kokiomis sąlygomis buvo išmatuotas priklausomas kintamasis; jo galimos reikšmės
# (faktoriaus lygmenys) yra tos skirtingos sąlygos, ir tiriama, ar nuo jų priklauso priklausomo kintamojo vidurkis; jį atpažinsi
# taip: tai ne pats išmatuotas skaičius ir ne objekto numeris, o kintamasis, kurio reikšmės yra sąlygų pavadinimai

# šiuo atveju faktorius: Method, tai yra rūšiavimo metodas su trimis lygmenimis (Education, Financial ir Convenient), kuriuos išbandė
# kiekvienas gyventojas (Subject); Subject kode irgi paverstas factor(), bet jis yra blokas, o ne tiriamasis faktorius

# kodėl ne paprasta ANOVA - vieno gyventojo matavimai tarpusavyje susiję, todėl pažeistas nepriklausomumas
######################################################################################################################################
waste_sorting_repeated_measures <- read_csv("waste_sorting_repeated_measures.csv")
waste_sorting_repeated_measures$Subject <- factor(waste_sorting_repeated_measures$Subject)
waste_sorting_repeated_measures$Method <- factor(waste_sorting_repeated_measures$Method)
metalRecycled_metoduStatistika <- waste_sorting_repeated_measures %>%
  group_by(Method) %>%
  summarise(reiksmiuSK = n(),
            vidurkis = mean(Metal_Recycled_kg),
            stNuokrypis = sd(Metal_Recycled_kg)) %>%
  mutate(standartinePaklaida = stNuokrypis / sqrt(reiksmiuSK),
         stjudentoKvantilis = qt(0.975, df = reiksmiuSK - 1),
         vidurkio_apatineRiba = vidurkis - stjudentoKvantilis * standartinePaklaida,
         vidurkio_virsutineRiba = vidurkis + stjudentoKvantilis * standartinePaklaida)
print(metalRecycled_metoduStatistika, width = Inf)
######################################################################################################################################
#  - Remiantis duomenimis, patikrinkite ar rūšiavimo metodas turi reikšmingos įtakos priklausomo kintamojo rezultatui.

# H0: μ_Education = μ_Financial = μ_Convenient, t. y. perdirbto metalo kiekio vidurkiai visiems metodams lygūs

# blokų nuokrypių kvadratų suma (SSBL) - sklaida, kurią paaiškina skirtumai tarp blokų (gyventojų)

# kodėl tai naudinga - skirtumai tarp gyventojų pašalinami iš paklaidų, todėl paklaidos mažesnės ir faktoriaus poveikį aptikti lengviau

# dalinis eta kvadratas blokuotų duomenų ANOVA - η² = SSA / (SSA + SSe); 
# rodo faktoriaus poveikį, eliminavus blokų (gyventojų) įtaką 
# (SSA - metodo nuokrypių kvadratų suma, SSe - paklaidų nuokrypių kvadratų suma)

# eliminavimas - gyventojų skirtumų pašalinimas: vertinant rūšiavimo metodo (Method) poveikį perdirbto metalo kiekiui
# (Metal_Recycled_kg), neskaičiuojama sklaida, kuri atsiranda dėl to, kad vieni gyventojai su visais trimis metodais
# perdirba daugiau metalo nei kiti; ši sklaida kyla iš žmogaus, ne iš metodo, todėl ją palikus metodo poveikis atrodytų silpnesnis

# Sferiškumas - kad ir kuriuos du faktoriaus lygmenis lygintum, blokų priklausomo kintamojo pokyčiai skiriasi panašiai. 
# Pavyzdžiui, pereinant nuo pirmojo lygmens prie antrojo, blokų reikšmės pasikeičia nuo 1 iki 2 vienetų. 
# Pereinant nuo pirmojo lygmens prie trečiojo, jos taip pat pasikeičia nuo 1 iki 2 vienetų.

# Greenhouse–Geisser pataisa (GG) - blokuotų duomenų ANOVA p reikšmės pataisymas, naudojamas, kai pažeista sferiškumo prielaida

# kodėl H0 atmetama klaidingai - čia H0 yra „visų metodų vidurkiai lygūs”. F testas daro prielaidą, kad visų metodų porų 
# skirtumų dispersijos vienodos (sferiskumas galioje). Kai jos nevienodos, F vien atsitiktinai dažniau būna didelis, 
# nei numato F skirstinys, todėl p gaunama per maža, ir H0 atmetama dažniau nei leidžia α


# Mauchly testas - tikrina sferiškumą
######################################################################################################################################
# Error(Subject/Method) - nurodo, kad kiekvienas gyventojas (Subject) matuotas visais metodais (Method), t. y. matavimai susieti blokais. 
# Taip aov() atskiria skirtumus tarp gyventojų nuo paklaidų

# [[1]] - tos dalies viduje paima pačią lentelę

# [1, "Sum Sq"] ir [2, "Sum Sq"] - paima Sum Sq reikšmę iš pirmos (Method) ir antros (Residuals) eilutės

# anova_test() atlieka tą patį kaip aov(... + Error(Subject/Method)), tik papildomai patikrina sferiškumą ir prireikus pataiso rezultatą

# dv - priklausomas kintamasis;

# wid - bloko (gyventojo) identifikatorius;

# within - faktorius, kurio visi lygmenys matuoti kiekvienam gyventojui
######################################################################################################################################
# Error: Subject - sklaida tarp gyventojų (blokų); ją tik pašaliname, netikriname;

# 1. ANOVA dalis

# Effect - tikrinamas faktorius, t. y. Method

# DFn - F statistikos skaitiklio, t. y. metodo nuokrypių kvadratų vidurkio, laisvės laipsniai: metodų
# skaičius − 1 = 3 − 1 = 2 (DFn - degrees of freedom numerator, skaitiklio laisvės laipsniai)

# DFd - F statistikos vardiklio, t. y. paklaidų nuokrypių kvadratų vidurkio, laisvės laipsniai: 
# (gyventojų skaičius − 1) · (metodų skaičius − 1) = 29 · 2 = 58 (DFd - degrees of freedom denominator, vardiklio laisvės laipsniai)

# F - metodo nuokrypių kvadratų vidurkis, padalintas iš paklaidų nuokrypių kvadratų vidurkio; rodo, 
# kiek kartų sklaida tarp metodų didesnė už atsitiktinę sklaidą (F - Fišerio statistika)

# p - tikimybė gauti tokį ar didesnį F, jei visų metodų vidurkiai lygūs

# p<.05 - žvaigždutė *, jei p mažesnė už 0.05

# ges - kokią sklaidos dalį paaiškina metodas, kai vardiklyje yra metodo, paklaidų ir gyventojų 
# skirtumų nuokrypių kvadratų sumos: ges = SSA / (SSA + SSBL + SSe) (ges - generalized eta squared, 
# apibendrintas eta kvadratas; SSA - metodo nuokrypių kvadratų suma; SSBL - blokų, t. y. gyventojų, 
# nuokrypių kvadratų suma; SSe - paklaidų nuokrypių kvadratų suma)

# 2. Mauchly's Test for Sphericity dalis

# W - Mauchly statistika nuo 0 iki 1; W = 1 reiškia, kad visų metodų porų skirtumų dispersijos vienodos,
# o kuo W mažesnis, tuo labiau jos skiriasi

# p - tikimybė gauti tokį ar mažesnį W, jei sferiškumas tenkinamas; kai p < 0.05, sferiškumas pažeistas

# p<.05 - žvaigždutė *, jei sferiškumas pažeistas

# 3. Sphericity Corrections dalis

# DF[GG] - pataisyti laisvės laipsniai: DFn · GGe ir DFd · GGe (DF - laisvės laipsniai)

# p[GG] - p reikšmė, apskaičiuota su pataisytais laisvės laipsniais; ja remiamės, kai sferiškumas pažeistas

# p[GG]<.05 - žvaigždutė *, jei pataisyta p mažesnė už 0.05

# HFe - Huynh–Feldt pataisos koeficientas; analogiškas GGe, tik mažiau griežtas, todėl šiek tiek 
# didesnis (HFe - Huynh–Feldt epsilon)

# DF[HF] - pataisyti laisvės laipsniai: DFn · HFe ir DFd · HFe

# p[HF] - p reikšmė su Huynh–Feldt pataisytais laisvės laipsniais

# p[HF]<.05 - žvaigždutė *, jei ši p mažesnė už 0.05

# 4. get_anova_table() išvestis

# tie patys stulpeliai kaip ANOVA dalyje; jei Mauchly testas parodė, kad sferiškumas pažeistas, 
# DFn, DFd ir p čia jau pataisyti Greenhouse–Geisser pataisa, todėl išvadoje remiamės šia lentele
######################################################################################################################################
metalRecycled_anovaModelis <- aov(Metal_Recycled_kg ~ Method + Error(Subject/Method), data = waste_sorting_repeated_measures)
summary(metalRecycled_anovaModelis)
metalRecycled_anovaSantrauka <- summary(metalRecycled_anovaModelis)
metalRecycled_metodoLentele <- metalRecycled_anovaSantrauka[["Error: Subject:Method"]][[1]]
metalRecycled_metodoKvadratuSuma <- metalRecycled_metodoLentele[1, "Sum Sq"]
metalRecycled_paklaiduKvadratuSuma <- metalRecycled_metodoLentele[2, "Sum Sq"]
metalRecycled_metodoKvadratuSuma / (metalRecycled_metodoKvadratuSuma + metalRecycled_paklaiduKvadratuSuma) * 100
metalRecycled_rmAnova <- waste_sorting_repeated_measures %>%
  anova_test(dv = Metal_Recycled_kg, wid = Subject, within = Method)
metalRecycled_rmAnova
get_anova_table(metalRecycled_rmAnova)
######################################################################################################################################
#  - Ar galime teigti, kad kuris nors metodas statistiškai reikšmingai pagerina rūšiavimo rezultatus (ar skiriasi priklausomo kintamojo 
#    vidurkis pagal metodą)?

# Holm korekcija - p reikšmių koregavimas, kai atliekami keli palyginimai vienu metu; ji padidina kiekvienos poros p reikšmę taip, kad 
# tikimybė, jog bent viename palyginime skirtumas bus rastas klaidingai, neviršytų α
######################################################################################################################################
# pairwise.t.test(reikšmės, grupės, ...) - atlieka t testą kiekvienai grupių porai ir pateikia p reikšmių lentelę

# p.adjust.method = "holm" - p reikšmės koreguojamos Holm metodu
######################################################################################################################################
pairwise.t.test(waste_sorting_repeated_measures$Metal_Recycled_kg,
                waste_sorting_repeated_measures$Method,
                paired = TRUE, p.adjust.method = "holm")
######################################################################################################################################
#  - Patikrinkite blokuotųjų duomenų dispersinės analizės prielaidas, parašykite pagrįstas išvadas apie duomenų tinkamumą analizei.

# skirtumas nuo sferiškumo - dispersijų lygybė tikrina pačių matavimų dispersijas, o sferiškumas
# tikrina metodų porų skirtumų dispersijas; skirtumų dispersijos priklauso ir nuo to, kaip stipriai susiję to paties gyventojo matavimai

# ekstremali išskirtis - reikšmė, nutolusi nuo dėžutės daugiau nei 3 · IQR;
# tokia išskirtis gali iškraipyti ANOVA rezultatus

# standartizuota paklaida - paklaida, padalinta iš jos standartinio nuokrypio; 
# jei jos absoliuti reikšmė didesnė už 3, stebėjimas laikomas įtartinu
######################################################################################################################################
# Metal_Recycled_kg ~ Method + Subject - Metal_Recycled_kg priklauso nuo Method ir Subject

# rstandard() - grąžina standartizuotas paklaidas, t. y. kiekvieną paklaidą, padalintą iš jos standartinio nuokrypio
######################################################################################################################################
metalRecycled_blokuModelis <- lm(Metal_Recycled_kg ~ Method + Subject, data = waste_sorting_repeated_measures)
metalRecycled_paklaidos <- residuals(metalRecycled_blokuModelis)
shapiro.test(metalRecycled_paklaidos)
qqnorm(metalRecycled_paklaidos, main = "Blokuotu duomenu ANOVA paklaidu Q-Q grafikas")
qqline(metalRecycled_paklaidos, col = "red")
metalRecycled_metoduNormalumas <- waste_sorting_repeated_measures %>%
  group_by(Method) %>%
  shapiro_test(Metal_Recycled_kg)
metalRecycled_metoduNormalumas
leveneTest(Metal_Recycled_kg ~ Method, data = waste_sorting_repeated_measures)
bartlett.test(Metal_Recycled_kg ~ Method, data = waste_sorting_repeated_measures)
waste_sorting_repeated_measures %>%
  group_by(Method) %>%
  identify_outliers(Metal_Recycled_kg)
metalRecycled_standartizuotosPaklaidos <- rstandard(metalRecycled_blokuModelis)
sum(abs(metalRecycled_standartizuotosPaklaidos) > 3)
######################################################################################################################################
