              # 1.UVOD

#1.1 Razlika izmedju visestruke hipoteze i vise pojedinacnih hipoteza

#Prilikom proglasavanja beznacajnih koeficijenata, treba biti pazljiv. Na primer,
#moze da se desi da prilikom testiranja dobijemo da su dva koeficijenta 
#beznacajna, ali prilikom izbacivanja jednog drugi postaje znacajan.
set.seed(216)
broj_prediktora<-2
x1 <- runif(50, -3, 3)
x2 <- x1 + rnorm(50, sd = 0.1) # x2 pravimo da bude korelisan sa x1
# y uzmemo da zavisi samo od x2
y <- 1 + 3*x2 + rnorm(50)
# Kada napravimo model i sa x1 i sa x2...
model <- lm(y ~ x1 + x2)
p_values <- summary(model)$coefficients[2:(broj_prediktora+1), "Pr(>|t|)"]
# Brojanje prediktora s p-vrednošću manjom od 0.05
significant_predictors <- sum(p_values < 0.05)
# Ispisivanje rezultata
cat("Broj prediktora s p-vrednošću manjom od 0.05:", significant_predictors)
# ... oba imaju povece p-vrednosti i nisu znacajni. Interesantna je vrednost
# koeficijenata - uz x1 je 1.14 a uz x2 1.84, koji u zbiru daju oko 3, sto je
# pravi koeficijent uz x2, ali posto su visoko korelisani x1 i x2, oni 'podele'
# taj uticaj.
summary(model)

# Izbacimo li x2 iz modela...
model2 <- lm(y ~ x1)
# ...x1 pokupi sav uticaj i postaje znacajan. Dodatno, koeficijent postaje 3
p_values <- summary(model)$coefficients[2:(broj_prediktora+1), "Pr(>|t|)"]
# Brojanje prediktora s p-vrednošću manjom od 0.05
significant_predictors <- sum(p_values < 0.05)
# Ispisivanje rezultata
cat("Broj prediktora s p-vrednošću manjom od 0.05:", significant_predictors)
summary(model2)
# Ista stvar vazi i ako izbacimo x1
model3 <- lm(y ~ x2)

p_values <- summary(model)$coefficients[2:(broj_prediktora+1), "Pr(>|t|)"]
# Brojanje prediktora s p-vrednošću manjom od 0.05
significant_predictors <- sum(p_values < 0.05)
summary(model3)
# Ispisivanje rezultata
cat("Broj prediktora s p-vrednošću manjom od 0.05:", significant_predictors)
# Ovaj efekat se dobija jer i x1 i x2 objasnjavaju isti uticaj na y, pa iako je
# taj uticaj znacajan (sto vidimo kad uzmemo samo jedan od prediktora), kad se
# oba prediktora ukljuce u model, mogu oba postati beznacajna, ili je mogao da
# jedan od njih pokupi sav uticaj.

# Pogledamo li malo bolje rezultate modelasa x1 i x2
summary(model)
# Vidimo da, iako su oba pojedinacno beznacajna, F-test na dnu nam ipak daje
# p-vrednost skoro nula - tj. ukazuje da se ne mogu svi koeficijenti izbaciti,
# vec da postoji jaka veza izmedju y i prediktora.
# Uz to, i R^2 nam je dosta veliki, sto ukazuje na istu stvar.

# Ovo ukazuje na korisnost F-testa i potvrdjuje pravilo da je bolje gledati
# rezultate testiranja za grupu koeficijenata nego vise pojedinacnih testova,
# jer grupni testovi bolje regulisu broj koeficijenata, a i smanjuju verovatnocu
# pravljenja greske prve vrste nego pri vise testiranja pojedinacnih prediktora.


# U slucaju velikog broja prediktora, prilikom testiranja pojedinacnih hipoteza
#mozemo da odbacimo tacnu nultu hipotezu cistom slucajnoscu. Na primer, ukoliko
#nam je nivo znacajnosti 5%, za 100 nezavisnih prediktora, koji svi
#predstavljaju slucajni sum, ocekivano je da dobijemo 5%*100=5 prediktora
#koji su znacajni, iako oni to zaista nisu.
set.seed(216)
broj_prediktora<-100
xs <- sapply(1:100, function(i) runif(1000, -3, 3))
xs <- data.frame(xs)
y <- rnorm(1000)
data <- data.frame(cbind(xs, y))
# Kada napravimo model...
model <- lm(y ~ ., data)
# Izdvajanje p-vrednosti za sve prediktore
p_values <- summary(model)$coefficients[2:(broj_prediktora+1), "Pr(>|t|)"]
# Brojanje prediktora s p-vrednošću manjom od 0.05
significant_predictors <- sum(p_values < 0.05)
# Ispisivanje rezultata
cat("Broj prediktora s p-vrednošću manjom od 0.05:", significant_predictors)


# Sto imamo veci broj prediktora, verovatnoca da slucajno
# dobijemo znacajan rezultat postaje veca, pa su nam potrebne korekcije pri
# testiranju vise prediktora.

# Primer gde cak i najgrublja od korekcija koje cemo raditi donosi ispravan
#zakljucak, u slucaju gde bismo doneli pogresan bez korekcija.
set.seed(216)
broj_prediktora<-3
x1 <- runif(50, -3, 3)
x2 <- runif(50, -3, 3)
x3 <- -x2 + rnorm(50, sd = 1)
# Y pravimo da zavisi samo od x1, a posto su x2 i x3 korelirani, model ce ih
# oba uzeti u obzir, ali sa suprotnim znakovima
y <- 5 + x1 + rnorm(50)
# Kada modeliramo y po svim prediktorima...
model <- lm(y ~ x1 + x2 + x3)
# Izdvajanje p-vrednosti za sve prediktore
p_values <- summary(model)$coefficients[2:(broj_prediktora+1), "Pr(>|t|)"]
# Brojanje prediktora s p-vrednošću manjom od 0.05
significant_predictors <- sum(p_values < 0.05)
# Ispisivanje rezultata
cat("Broj prediktora s p-vrednošću manjom od 0.05:", significant_predictors)
# ... dobijamo da su sva tri znacajna. Ali x2 i x3 imaju p-vrednosti 0.03, sto
# kada pomnozimo sa 3, sto je br. prediktora, dobijamo korigovane p-vrednosti
# od 0.09, sto vise nije znacajno sa nivoom zncajnosti 0.05.
sum(p_values < 0.05/broj_prediktora)


              #2. Metode korekcije
# Postavka simulacije
set.seed(126)  # Postavljamo seme za reproduktivnost rezultata
num_samples <- 20 # Broj uzoraka
sample_size <- 50  # Veličina svakog uzorka
alpha <- 0.05  # Nivo značajnosti
broj_simulacija <- 1000

# Simulacija
simulacija <- function(num_samples, sample_size, alpha, broj_simulacija)
{
  # Inicijalizujemo brojač za odbačene hipoteze
  rejected_count_no_corection <- 0
  rejected_count_bonferroni <- 0
  rejected_count_holm <- 0
  rejected_count_hochberg <- 0 
  rejected_count_hommel <- 0
  rejected_count_bh <- 0
  rejected_count_by <- 0  
  
  for (i in 1:broj_simulacija) {
    # Generisanje podataka za uzorke sa istom srednjom vrednošću
    means <- rep(0, num_samples)  # Svi uzorci imaju istu srednju vrednost (nulta hipoteza)
    samples <- lapply(means, function(mu) rnorm(sample_size, mean = mu))
    
    # Primena t-testa na svaki uzorak
    p_values <- sapply(samples, function(sample) t.test(sample)$p.value)
    
    # Bez korekcije
    p_values_no_corection <- p_values
    if (any(p_values_no_corection < alpha)) {
      rejected_count_no_corection <- rejected_count_no_corection + 1
    }
    
    # Bonferroni korekcija
    p_values_bonferroni <- p.adjust(p_values,method = "bonferroni")
    if (any(p_values_bonferroni < alpha)) {
      rejected_count_bonferroni <- rejected_count_bonferroni + 1
    }
    
    # Holm korekcija
    p_values_hochberg <- p.adjust(p_values,method = "hochberg")
    if (any(p_values_hochberg < alpha)) {
      rejected_count_holm <- rejected_count_holm + 1
    }
    
    # Hochberg korekcija
    p_values_hommel <- p.adjust(p_values,method = "hommel")
    if (any(p_values_hommel < alpha)) {
      rejected_count_hochberg <- rejected_count_hochberg + 1
    }
    
    # Hommel korekcija
    p_values_holm <- p.adjust(p_values,method = "holm")
    if (any(p_values_holm < alpha)) {
      rejected_count_hommel <- rejected_count_hommel + 1
    }
    
    # Benjamini-Hochberg (BH) korekcija
    p_values_bh <- p.adjust(p_values, method = "BH")
    if (any(p_values_bh < alpha)) {
      rejected_count_bh <- rejected_count_bh + 1
    }
    
    # Benjamini-Yekutieli (BY) korekcija
    p_values_by <- p.adjust(p_values, method = "BY")
    if (any(p_values_by < alpha)) {
      rejected_count_by <- rejected_count_by + 1
    }
  }

  # Procena verovatnoće greške prve vrste za sve metode
  prob_type_I_error_bh <- rejected_count_bh / broj_simulacija
  prob_type_I_error_bonferroni <- rejected_count_bonferroni / broj_simulacija
  prob_type_I_error_holm <- rejected_count_holm / broj_simulacija
  prob_type_I_error_hochberg <- rejected_count_hochberg / broj_simulacija
  prob_type_I_error_hommel <- rejected_count_hommel / broj_simulacija
  prob_type_I_error_by <- rejected_count_by / broj_simulacija
  prob_type_I_error_no_corection <- rejected_count_no_corection / broj_simulacija
  
  vrste_gresaka<-c(prob_type_I_error_no_corection, prob_type_I_error_bonferroni, prob_type_I_error_holm, prob_type_I_error_hochberg, prob_type_I_error_hommel, prob_type_I_error_bh, prob_type_I_error_by)
  vrste_korekcije <-c("bez korekcije", "Bonferroni", "Holm", "Hochberg", "Hommel", "BH", "BY")
  
  # Kreiranje data frame-a
  error_df <- data.frame(
    "Metod" = vrste_korekcije,
    "Verovatnoća greške prve vrste" = vrste_gresaka
  )
  
  # Sortiranje data frame-a po drugoj koloni (Verovatnoća greške prve vrste)
  sorted_error_df <- error_df[order(error_df$Verovatnoća.greške.prve.vrste), ]
  
  # Ispis rezultata iz data frame-a
  cat("Ispis rezultata:\n")
  for (i in 1:nrow(sorted_error_df)) {
    cat("Verovatnoća greške prve vrste za", sorted_error_df[i, 1], "metod : ", sorted_error_df[i, 2], "\n")
  }
}
simulacija(num_samples, sample_size, alpha, broj_simulacija)



# Primer simulacije sa svim nezavisnim prediktorima
broj_prediktora <- 100  # Broj nezavisnih prediktora
counter <- 0  # Brojač za odbačene hipoteze

# Petlja za simulaciju
for (i in 1:broj_simulacija) {
  set.seed(216)  # Postavljanje semena radi reproduktibilnosti rezultata
  
  # Generisanje nezavisnih prediktora i ciljne promenljive
  xs <- sapply(1:broj_prediktora, function(i) rnorm(1000))  # Generisanje nezavisnih prediktora
  y <- rnorm(1000,1)  # Generisanje ciljne promenljive
  data <- data.frame(cbind(xs, y))  # Kreiranje podataka
  
  # Fiting linearnog modela
  model <- lm(y ~ ., data)
  summary(model)  # Ispisivanje sumarne statistike modela
  
  # Izdvajanje p-vrednosti i računanje broja odbačenih hipoteza
  p_values <- summary(model)$coefficients[2:(broj_prediktora+1),"Pr(>|t|)"]  # Izdvajanje p-vrednosti
  sum(p_values < alpha)  # Broj odbačenih hipoteza bez korekcije
  p_values_by <- p.adjust(p_values, method = "bonferroni")  # Bonferroni korekcija
  sum(p_values_by < alpha)  # Broj odbačenih hipoteza sa Bonferroni korekcijom
  
  # Provera da li je bilo odbačenih hipoteza sa Bonferroni korekcijom
  if(sum(p_values_by < alpha) > 0){
    counter <- counter + 1
  }
}
counter  # Ispisivanje broja simulacija u kojima je bila odbačena bar jedna hipoteza

# Primer simulacije sa zavisnim prediktorima
broj_prediktora <- 100  # Broj nezavisnih prediktora
broj_zavisnih_prediktora <- 10  # Broj zavisnih prediktora

# Generisanje zavisnih prediktora
set.seed(123)
xs <- sapply(1:broj_prediktora, function(i) rnorm(1000))
y <- rnorm(1000,1)
for(k in 1 : broj_zavisnih_prediktora){
  y = y + xs[,k]
}
data <- data.frame(cbind(xs, y))

# Fiting linearnog modela sa zavisnim prediktorima
model <- lm(y ~ ., data)
summary(model)  # Ispisivanje sumarne statistike modela sa zavisnim prediktorima

# Izdvajanje p-vrednosti i računanje broja odbačenih hipoteza
p_values <- summary(model)$coefficients[2:(broj_prediktora+1),"Pr(>|t|)"]  # Izdvajanje p-vrednosti
sum(p_values < alpha)  # Broj odbačenih hipoteza bez korekcije
p_values_bonf <- p.adjust(p_values, method = "bonferroni")  # Bonferroni korekcija
sum(p_values_by < alpha)  # Broj odbačenih hipoteza sa Bonferroni korekcijom

# Primer simulacije sa zavisnim prediktorima sa različitim korelacijama (rastu linearno)
broj_prediktora <- 100  # Broj nezavisnih prediktora
broj_zavisnih_prediktora <- 10  # Broj zavisnih prediktora

# Generisanje zavisnih prediktora sa različitim korelacijama
set.seed(123)
xs <- sapply(1:broj_prediktora, function(i) rnorm(1000))
y <- rnorm(1000,1)
for(k in 1 : broj_zavisnih_prediktora){
  y = y + 0.01*k*xs[,k]
}
data <- data.frame(cbind(xs, y))

# Fiting linearnog modela sa zavisnim prediktorima sa različitim korelacijama
model <- lm(y ~ ., data)
summary(model)  # Ispisivanje sumarne statistike modela sa zavisnim prediktorima sa različitim korelacijama

# Izdvajanje p-vrednosti i računanje broja odbačenih hipoteza
p_values <- summary(model)$coefficients[2:(broj_prediktora+1),"Pr(>|t|)"]  # Izdvajanje p-vrednosti
sum(p_values < alpha)  # Broj odbačenih hipoteza bez korekcije
p_values_bonf <- p.adjust(p_values, method = "bonferroni")  # Bonferroni korekcija
sum(p_values_bonf < alpha)  # Broj odbačenih hipoteza sa BY korekcijom
p_values_by <- p.adjust(p_values, method = "BY")  # BY korekcija
sum(p_values_by < alpha)  # Broj odbačenih hipoteza sa BY korekcijom

