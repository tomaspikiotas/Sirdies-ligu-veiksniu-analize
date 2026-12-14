# .csv failo nuskaitymas
duomenys <- read.csv(file = "heart_cleveland_upload.csv")

# Stulpelių pervadinimas
colnames(x = duomenys) <- c("amzius", 
                            "lytis", 
                            "krutines_skausmo_tipas",
                            "spaudimas_ramybe", 
                            "cholesterolis", 
                            "cukraus_kiekis", 
                            "kardiograma_ramybe", 
                            "sirdies_ritmas_kruvis", 
                            "angina_kruvis", 
                            "kardiogramos_santykis", 
                            "ST_nuolydis", 
                            "kraujagysliu_skaicius", 
                            "talio_streso_testas", 
                            "diagnoze")

# NA reikšmių dalis kiekviename stulpelyje
colSums(is.na(duomenys)) / nrow(duomenys) * 100

# Kintamųjų tipai
str(duomenys)

# Kintamųjų tipų pakeitimas į reikiamus
duomenys$lytis <- factor(x = duomenys$lytis, 
                         levels = c(0, 1), 
                         labels = c("moteris", "vyras"))
duomenys$krutines_skausmo_tipas <- factor(x = duomenys$krutines_skausmo_tipas, 
                                          levels = c(0, 1, 2, 3), 
                                          labels = c("tipine_angina", "netipine_angina", "nesusijes_skausmas", "besimptomis"))
duomenys$cukraus_kiekis <- factor(x = duomenys$cukraus_kiekis, 
                                  levels = c(0, 1), 
                                  labels = c("> 120", "<= 120"))
duomenys$kardiograma_ramybe <- factor(x = duomenys$kardiograma_ramybe, 
                                      levels = c(0, 1, 2), 
                                      labels = c("norma", "anomalija", "hipertrofija"))
duomenys$angina_kruvis <- factor(x = duomenys$angina_kruvis, 
                                 levels = c(0, 1), 
                                 labels = c("ne", "taip"))
duomenys$ST_nuolydis <- factor(x = duomenys$ST_nuolydis, 
                               levels = c(0, 1, 2), 
                               labels = c("kylantis", "plokscias", "besileidziantis"))
duomenys$talio_streso_testas <- factor(x = duomenys$talio_streso_testas, 
                                       levels = c(0, 1, 2), 
                                       labels = c("norma", "fiksuotas_defektas", "griztamas_defektas"))
duomenys$diagnoze <- factor(duomenys$diagnoze, 
                            levels = c(0, 1), 
                            labels = c("neserga", "serga"))

# Duomenų tipai tinkami
str(duomenys)

# Kintamųjų skaitnės charakteristikos
summary(duomenys)

# Amžiaus histograma
jpeg("Amziaus_histograma.jpeg")
hist(x = duomenys$amzius, 
     xlab = "Amžiaus intervalai",
     ylab = "Dažnis",
     main = "")
dev.off()

# Lyčių pasiskirstymas
jpeg("Lyciu_pasiskirstymas.jpeg")
barplot(height = table(duomenys$lytis))
dev.off()

# Širdies ligų diagnozių pasiskirstymas
jpeg("Diagnozes_pasiskirstymas.jpeg")
barplot(height = table(duomenys$diagnoze))
dev.off()

# Hipotezė apie sergančių ir nesergančių amžiaus vidurkių lygybę
t.test(duomenys$amzius ~ duomenys$diagnoze)
t.test(x = subset(x = duomenys, 
                  subset = diagnoze == "neserga", 
                  select = amzius), 
       y = subset(x = duomenys, 
                  subset = diagnoze == "serga", 
                  select = amzius))

# Funkcija, pagal kurią hipotezė priimama / atmetama sudarant kritinę sritį
t_testas_kritine_sritis <- function(x, y, reiksmingumo_lygmuo = 0.05)
{
  # Įvedami kintamieji, kurie bus reikalingi skaičiuojant statistiką
  n_x <- length(x)
  n_y <- length(y)
  x_vidurkis <- mean(x)
  y_vidurkis <- mean(y)
  x_standartinis_nuokrypis <- sd(x)
  y_standartinis_nuokrypis <- sd(y)
  
  # Statistikos apskaičiavimas – kadangi apie imčių dispersijas nieko negalima pasakyti, naudojama formulė Welcho t testo statistikai apskaičiuoti
  statistika <- (x_vidurkis - y_vidurkis) / sqrt((x_standartinis_nuokrypis^2 / n_x) + (y_standartinis_nuokrypis^2 / n_y))
  
  # Stjudento dėsnio laisvės laipsniai skaičiuojami pagal Welch–Satterthwaite formulę
  laisves_laipsniai <- ((x_standartinis_nuokrypis^2 / n_x) + (y_standartinis_nuokrypis^2 / n_y))^2 / ((((x_standartinis_nuokrypis^2 / n_x)^2) / (n_x - 1)) + (((y_standartinis_nuokrypis^2 / n_y)^2) / (n_y - 1)))
  
  # Sudaroma kritinė sritis: kadangi alternatyva dvipusė, reikšmingumo lygmenį reikia dalinti iš dviejų
  # Apskaičiuojama kritinė reikšmė
  # Pagal apibrėžimą tai yra Stjudento dėsnio su df laisvės laipsnių (reikšmingumo lygmuo / 2) lygio kvantilis
  kritine_reiksme <- abs(qt(p = reiksmingumo_lygmuo / 2, df = laisves_laipsniai))
  
  # Kritinės srities intervalai yra simetriški, todėl uždėjus modulį jie sutaps
  # Jeigu statistika yra didesnė už kritinę reikšmę, t. y. patenka į kritinę sritį ir nulinė hipotezė atmetama, kintamasis „rezultatas“ grąžins TRUE reikšmę, priešingu atveju – FALSE reikšmę
  rezultatas <- abs(statistika) > kritine_reiksme
  
  cat("Statistikos t reikšmė: ", statistika, "\n")
  cat("Kritinė reikšmė: ", kritine_reiksme, "\n")
  cat("Laisvės laipsniai: ", laisves_laipsniai, "\n")
  cat("Nulinė hipotezė atmetama: ", rezultatas)
}
# Patikrinimas
t_testas_kritine_sritis(x = subset(x = duomenys,
                                   subset = diagnoze == "neserga",
                                   select = amzius)$amzius, 
                        y = subset(x = duomenys,
                                   subset = diagnoze == "serga",
                                   select = amzius)$amzius)

# Hipotezė apie sergančių ir nesergančių cholesterolio vidurkių lygybę
t.test(duomenys$cholesterolis ~ duomenys$diagnoze)
t_testas_kritine_sritis(x = subset(x = duomenys,
                                   subset = diagnoze == "neserga",
                                   select = cholesterolis)$cholesterolis,
                        y = subset(x = duomenys,
                                   subset = diagnoze == "serga",
                                   select = cholesterolis)$cholesterolis)

# Funkcija, kurioje hipotezė priimama / atmetama sudarant kritinę sritį
chi_kvadrato_testas <- function(x, y, reiksmingumo_lygmuo = 0.05)
{
  # Įvedami kintamieji, reikalingi skaičiavimams
  # Naudojant funkciją table() sudaroma požymių dažnių lentelė
  lentele = table(x = x, y = y)
  eiluciu_skaicius <- nrow(lentele)
  stulpeliu_skaicius <- ncol(lentele)
  eiluciu_suma <- apply(X = lentele, MARGIN = 1, FUN = sum)
  stulpeliu_suma <- apply(X = lentele, MARGIN = 2, FUN = sum)
  stebiniu_skaicius <- sum(lentele)
  tiketini_atvejai <- matrix(nrow = eiluciu_skaicius, ncol = stulpeliu_skaicius)
  
  # Apskaičiuojami tikėtini atvejai patekti į vieną ar kitą grupę (teorinėje dalyje tai atitinka e_ij pažymėjimus)
  for (i in 1:eiluciu_skaicius)
    for (j in 1:stulpeliu_skaicius)
      tiketini_atvejai[i, j] <- (eiluciu_suma[i] * stulpeliu_suma[j]) / stebiniu_skaicius
  
  statistika <- 0
  
  # Pagal formulę apskaičiuojama kriterijaus statistika
  for (i in 1:eiluciu_skaicius)
    for(j in 1:stulpeliu_skaicius)
      statistika = statistika + ((lentele[i, j] - tiketini_atvejai[i, j])^2 / tiketini_atvejai[i, j])
  
  # Kritinės reikšmės ir jos laisvės laipsnių radimas
  k = (eiluciu_skaicius - 1) * (stulpeliu_skaicius - 1)
  kritine_reiksme <- qchisq(p = reiksmingumo_lygmuo, df = k)
  
  # Hipotezės priėmimas arba atmetimas
  rezultatas = abs(statistika) > abs(kritine_reiksme)
  
  # Rezultatai, kurie turėtų sutapti su funkcijos chisq.test() rezultatais
  cat("Statistika: ", statistika, "\n")
  cat("Laisvės laipsniai: ", k, "\n")
  cat("Kritinė reikšmė: ", kritine_reiksme, "\n")
  cat("Nulinė hipotezė atmetama:", rezultatas)
}

# Hipotezė apie lyties ir širdies ligos diagnozės prikausomybę
chisq.test(x = duomenys$lytis, y = duomenys$diagnoze, correct = FALSE)
chi_kvadrato_testas(x = duomenys$lytis, y = duomenys$diagnoze)

# Lyties ir širdies ligos diagnozės dažnių lentelė
lyties_diagnozes_lentele <- table(x = duomenys$lytis, y = duomenys$diagnoze)

# Sergamumo palyginimas pagal lytis
serganciu_moteru_santykis <- lyties_diagnozes_lentele["moteris", "serga"] / sum(lyties_diagnozes_lentele["moteris", ])
cat("Sergančių širdies ligomis moterų santykis su visų moterų skaičiumi: ", serganciu_moteru_santykis)

serganciu_vyru_santykis <- lyties_diagnozes_lentele["vyras", "serga"] / sum(lyties_diagnozes_lentele["vyras", ])
cat("Sergančių širdies ligomis vyrų santykis su visų vyrų skaičiumi: ", serganciu_vyru_santykis)

# Hipotezė apie cukraus kiekio ir širdies ligos diagnozės priklausomybę
chisq.test(x = duomenys$cukraus_kiekis, y = duomenys$diagnoze, correct = FALSE)
chi_kvadrato_testas(x = duomenys$cukraus_kiekis, y = duomenys$diagnoze)

# Cukraus kiekio ir širdies ligos diagnozės dažnių lentelė
table(x = duomenys$cukraus_kiekis, y = duomenys$diagnoze)

# Hipotezė apie krūtinės skausmo tipą ir širdies ligos diagnozę
chisq.test(x = duomenys$krutines_skausmo_tipas, y = duomenys$diagnoze, correct = FALSE)
chi_kvadrato_testas(x = duomenys$krutines_skausmo_tipas, y = duomenys$diagnoze)

# Krūtinės skausmo tipo ir širdies ligos diagnozės dažnių lentelė
skausmo_diagnozes_lentele <- table(x = duomenys$krutines_skausmo_tipas, y = duomenys$diagnoze)

# Sergantys pacientai pagal krūtinės skausmo tipą
tipine_angina_santykis <- skausmo_diagnozes_lentele["tipine_angina", "serga"] / sum(skausmo_diagnozes_lentele["tipine_angina", ])

cat("Sergančių pacientų, kuriems pasireiškia krūtinės skausmas dėl tipinės anginos, dalis: ", tipine_angina_santykis, "\n")

netipine_angina_santykis <- skausmo_diagnozes_lentele["netipine_angina", "serga"] / sum(skausmo_diagnozes_lentele["netipine_angina", ])

cat("Sergančių pacientų, kuriems pasireiškia krūtinės skausmas dėl netipinės anginos, dalis: ", netipine_angina_santykis, "\n")

nesusijes_skausmas_santykis <- skausmo_diagnozes_lentele["nesusijes_skausmas", "serga"] / sum(skausmo_diagnozes_lentele["nesusijes_skausmas", ])

cat("Sergančių pacientų, kuriems pasireiškia krūtinės skausmas dėl nesusijusio su angina skausmo, dalis: ", nesusijes_skausmas_santykis, "\n")

besimptomis_santykis <- skausmo_diagnozes_lentele["besimptomis", "serga"] / sum(skausmo_diagnozes_lentele["besimptomis", ])

cat("Sergančių pacientų, kuriems pasireiškia krūtinės skausmas dėl besimptomio skausmo, dalis: ", besimptomis_santykis)