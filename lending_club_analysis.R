## *******************************************************##
##       PROJECT WORK - LENDING CLUB - IVAN CERELLA       ##
##      "Il tasso d'interesse remunera il rischio?"       ##
##    METODI STATISTICI PER IL DATA MINING. D46000054     ##
## *******************************************************##

install.packages(c("data.table", "R.utils"))   # installo i pacchetti per visualizzare i dati
library(data.table)

file_raw <- "accepted_2007_to_2018Q4.csv.gz"

names(fread(file_raw, nrows = 0))   # nomi delle 151 colonne/variabili
fread(file_raw, nrows = 1000)            # prime 1.000 righe

# ---- VARIABILI --------------------------------------------------------------
# 43 variabili predittive: informazioni note al momento della richiesta di prestito
predictor_vars <- c(
  # condizioni del prestito e profilo del debitore
  "loan_amnt", "emp_length", "home_ownership", "annual_inc", "verification_status", "purpose", "dti",
  # storia creditizia
  "delinq_2yrs", "earliest_cr_line", "fico_range_low","fico_range_high","inq_last_6mths", "mths_since_last_delinq",
  "open_acc", "pub_rec", "revol_bal", "revol_util", "total_acc",
  # utilizzo del credito e numero di conti
  "tot_cur_bal", "total_rev_hi_lim", "acc_open_past_24mths", "avg_cur_bal", "bc_open_to_buy", "bc_util",
  "mo_sin_old_rev_tl_op", "mo_sin_rcnt_tl", "mort_acc", "mths_since_recent_inq", "num_accts_ever_120_pd",
  "num_actv_bc_tl", "num_actv_rev_tl", "num_bc_sats", "num_bc_tl", "num_il_tl", "num_op_rev_tl",
  "num_rev_accts", "num_tl_op_past_12m", "pct_tl_nvr_dlq", "percent_bc_gt_75", "pub_rec_bankruptcies",
  "tot_hi_cred_lim", "total_bal_ex_mort", "total_bc_limit")

# 5 variabili di esito: successive all'erogazione, servono a misurare il rischio realizzato ex-post
outcome_vars <- c("loan_status", "funded_amnt", "total_pymnt", "collection_recovery_fee", "last_pymnt_d")

# 4 variabili di riferimento: tasso (oggetto dell'analisi), mese di erogazione (filtro 2012-2014), 
# grado (benchmark),  rata (serve a riconoscere i tassi modificati, poi si elimina)
reference_vars <- c("int_rate", "issue_d", "grade", "installment")

# 2 variabili di controllo: id (controllo dei duplicati) e term (filtro); si eliminano dopo l'uso
control_vars <- c("id", "term")

df <- fread(file_raw, select = c(control_vars, reference_vars, outcome_vars, predictor_vars), na.strings = c("", "NA"))

# UNITÀ 
# prestiti a 36 mesi erogati nel 2012-2014 con esito finale noto

df <- df[trimws(term) == "36 months" &
         as.integer(substr(issue_d, 5, 8)) %in% 2012:2014 &   # issue_d è ad. es. "Dec-2014"
         loan_status %in% c("Fully Paid", "Charged Off")]

df[, fico_score := (fico_range_low + fico_range_high) / 2] # media per ottenere il punteggio FICO
df[, c("fico_range_low", "fico_range_high") := NULL]

sum(duplicated(df$id))                 
df[, c("id", "term") := NULL]          # tolgo le variabili di controllo
dim(df)                                
table(df$loan_status)                  

# PRE-PROCESSING DEI DATI

# 1) LIBRARIES DA CARICARE 
install.packages("VIM")
library(VIM) # grafici e imputazione dei valori mancanti

install.packages("corrplot")
library(corrplot) # grafico delle correlazioni

install.packages("moments")
library(moments) # indici di asimmetria

install.packages("fastDummies")
library(fastDummies) # codifica disgiuntiva

install.packages("ggplot2")
library(ggplot2) # visualizzazione dei dati

install.packages("dplyr")
library(dplyr) # manipolazione dei dati


# 2) CARICAMENTO DATAFRAME 
df <- as.data.frame(df)
dim(df) # carico il dataframe e verifico la dimensione

# Variabili di controllo:
df$row_id <- 1:nrow(df) # posizione del prestito nel dataset selezionato: serve a ritrovarlo dopo la divisione
df$issue_ym <- as.integer(substr(df$issue_d, 5, 8)) * 100 + match(substr(df$issue_d, 1, 3), month.abb) # es. 201208
df$defaulted <- ifelse(df$loan_status == "Charged Off", 1, 0) # 1 = Charged Off, 0 = Fully Paid


# 3) PULIZIA DEI DATI 
## 3.1) Caratteristiche del dataframe
head(df)
summary(df)

## 3.2) Duplicati e codifiche incoerenti
vars_orig <- setdiff(names(df), c("row_id", "issue_ym", "defaulted"))
sum(duplicated(df[, vars_orig]))      #righe identiche in tutte le variabili

table(df$home_ownership) 
# NONE e ANY sono modalità quasi vuote e hanno lo stesso significato di OTHER: le unisco
df$home_ownership[df$home_ownership %in% c("NONE", "ANY")] <- "OTHER"
table(df$home_ownership) # OTHER = 76
table(df$verification_status)
table(df$purpose)
table(df$grade)
table(df$emp_length, useNA = "ifany")
# le altre modalità sono coerenti

## 3.3) Valori inammissibili e incoerenze logiche
# verifico il dominio di ogni riga e valuto se ci sono incoerenze
sum(df$annual_inc <= 0)                           # reddito non positivo
sum(df$dti < 0)                                   # dti negativo
sum(df$open_acc > df$total_acc)                   # più conti aperti che conti totali
sum(df$pub_rec_bankruptcies > df$pub_rec)         # fallimenti > registri pubblici
sum(df$num_bc_sats > df$num_bc_tl, na.rm = TRUE)  # carte "soddisfacenti" > carte totali
sum(df$num_actv_rev_tl > df$num_rev_accts, na.rm = TRUE)
sum(df$funded_amnt > df$loan_amnt)                # importo finanziato > importo richiesto
sum(df$total_pymnt < 0)                           # pagamenti negativi
sum(df$pct_tl_nvr_dlq > 100, na.rm = TRUE)        # percentuali oltre 100
sum(df$percent_bc_gt_75 > 100, na.rm = TRUE)
# ultimo pagamento precedente alla data di emissione
last_pym <- as.integer(substr(df$last_pymnt_d, 5, 8)) * 100 + match(substr(df$last_pymnt_d, 1, 3), month.abb)
sum(last_pym < df$issue_ym, na.rm = TRUE)
# non ci sono valori inammissibili o incoerenze

# Vincoli logici violati
logic <- which(df$total_bal_ex_mort > df$tot_cur_bal)    # saldo escluso il mutuo > saldo totale
length(logic)                                            
df$total_bal_ex_mort[logic] <- df$tot_cur_bal[logic]

logic <- which(df$num_actv_bc_tl > df$num_actv_rev_tl)   # carte attive > conti revolving attivi
length(logic)                                            
df$num_actv_bc_tl[logic] <- df$num_actv_rev_tl[logic] 

# Valore segnaposto 9999999: NA
sum(df$total_rev_hi_lim == 9999999, na.rm = TRUE) 
sum(df$tot_hi_cred_lim == 9999999, na.rm = TRUE)     
df$total_rev_hi_lim[which(df$total_rev_hi_lim == 9999999)] <- NA
df$tot_hi_cred_lim[which(df$tot_hi_cred_lim == 9999999)] <- NA

# Valori anomali ma ammissibili
sum(df$revol_util > 100, na.rm = TRUE)               # 806 prestiti con utilizzo oltre il 100% del fido
max(df$revol_util, na.rm = TRUE)                     # 892.3% : saldo 2677 su un fido di 300
sum(df$bc_util > 100, na.rm = TRUE)                  # 5528 (massimo 339.6%)
sum(df$tot_cur_bal > df$tot_hi_cred_lim, na.rm = TRUE)               
sum(df$bc_util == 0 & df$percent_bc_gt_75 > 0, na.rm = TRUE)         
sum(df$revol_util == 0 & df$revol_bal > 0, na.rm = TRUE)             
sum(df$inq_last_6mths > 0 & df$mths_since_recent_inq > 6, na.rm = TRUE)  
sum(df$open_acc == 0)                                # 5
sum(df$loan_status == "Charged Off" & df$total_pymnt >= df$funded_amnt)  # insolventi con incassi >= importo finanziato
# Charged Off con incassi >= importo: gli incassi comprendono capitale, interessi e recuperi.
# Non significa che abbiano restituito tutto il capitale


### Tasso incoerente con il grado: elimino le righe
# Il tasso è la variabile oggetto dell'analisi: non si può correggere né imputare
tapply(df$int_rate, df$grade, min)   # il minimo è 6.0 anche per B, C, D, E e G: troppo basso per quei gradi
table(df$grade[df$int_rate == 6])    

## Prestiti con tasso modificato dopo la concessione
r <- df$int_rate / 1200
expected_installment <- df$funded_amnt * r / (1 - (1 + r)^-36)
rate_modified <- abs(df$installment - expected_installment) > 1
sum(rate_modified)                                  
table(df$int_rate[rate_modified] == 6)              
table(df$grade[rate_modified & df$int_rate == 6])   
table(df$loan_status[rate_modified])               
df <- df[!rate_modified, ]
df$installment <- NULL               # contiene il tasso: non va usata come predittore
rm(r, expected_installment)
nrow(df)                           
tapply(df$int_rate, df$grade, min)   
# da A a D il minimo resta 6: 7 prestiti al 6% hanno la rata coerente (1 di grado A, 6 di grado B-D)

## 3.4) VALORI MANCANTI 
sum(is.na(df))  
countNA(df)

num_na <- colSums(is.na(df))
tab_na <- data.frame(variable = names(num_na),
                     num_na = num_na,
                     perc_na = round(num_na / nrow(df) * 100, 2),
                     row.names = NULL)
tab_na <- tab_na[tab_na$num_na > 0, ]       # solo variabili con NA
tab_na <- tab_na[order(-tab_na$num_na), ]   # in ordine decrescente
tab_na  

# Per riga
na_row <- rowSums(is.na(df))
table(na_row)                   # nessuna riga ha tra 9 e 14 NA
round(mean(na_row == 0) * 100, 1) # % righe complete: 38% 
sum(na_row >= 15)  

# Combinazioni di variabili mancanti insieme
vars_na <- names(num_na)[num_na > 0]
combNA <- aggr(df[, vars_na], plot = FALSE)
summary(combNA)
plot(combNA, numbers = TRUE, prop = FALSE, sortVars = TRUE, cex.axis = 0.45, cex.numbers = 0.5,
     gap = 2, ylabs = c("Numero di mancanti", "Combinazioni di mancanti"))

### 3.4.2) Mancano in un blocco del 2012
missing_2012 <- arrange(summarise(group_by(df, issue_ym),
                                      n_loans = n(),
                                      num_na = sum(is.na(tot_cur_bal)),
                                      perc_na = round(mean(is.na(tot_cur_bal)) * 100, 1)),
                            issue_ym)
as.data.frame(missing_2012[missing_2012$issue_ym <= 201212, ])
# gen-lug 2012 = 100%, agosto circa 84%, da settembre quasi 0
# Le 15 variabili del blocco mancano insieme sulle stesse 22545 righe, tutte del 2012

## Il blocco 2012, riga per riga
# le 15 variabili che mancano insieme nel 2012 (servono al grafico e al punto 3.4.2)
block_vars <- c("tot_cur_bal", "total_rev_hi_lim", "avg_cur_bal", "mo_sin_old_rev_tl_op", "mo_sin_rcnt_tl",
                "num_accts_ever_120_pd", "num_actv_bc_tl", "num_actv_rev_tl", "num_bc_tl", "num_il_tl",
                "num_op_rev_tl", "num_rev_accts", "num_tl_op_past_12m", "pct_tl_nvr_dlq", "tot_hi_cred_lim")

ggplot(tab_na, aes(x = reorder(variable, perc_na), y = perc_na, fill = variable %in% block_vars)) +
  geom_col(color = "black") +
  geom_text(aes(label = perc_na), hjust = -0.2, size = 2.5) +                  # percentuale in fondo alla barra
  scale_fill_manual(values = c("steelblue", "orange"), labels = c("Altre", "Blocco 2012"), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  coord_flip() +
  labs(title = "Percentuale di valori mancanti per variabile", x = "Variabile", y = "% di NA") +
  theme_classic()
n_na_block <- rowSums(is.na(df[, block_vars]))
table(n_na_block)                         
df$imputed_block <- n_na_block == 15       # prestiti del blocco, per il controllo dopo l'MFA

# Il blocco dipende dal rischio?
tapply(df$defaulted, is.na(df$tot_cur_bal), mean)
# differenza piccola

### 3.4.3) Grafici 
# Uso un campione casuale di 5000 prestiti: l'intero dataset è troppo pesante per questi grafici
set.seed(123)
na_sample <- df[sample(nrow(df), 5000), ]

# matrixplot ordinato per periodo
matrixplot(na_sample[, c("issue_ym", "tot_cur_bal", "num_il_tl", "pct_tl_nvr_dlq", "mort_acc",
                        "bc_util", "revol_util", "mths_since_last_delinq", "mths_since_recent_inq")],
           sortby = "issue_ym",
           labels = c("issue_ym", "tot_cur_bal", "num_il_tl", "pct_nvr_dlq", "mort_acc",
                      "bc_util", "revol_util", "since_delinq", "since_inq"),
           main = "Mancanti per mese di emissione")

# emp_length manca di più in certe modalità di verification_status? (differenze = ipotesi MAR)
na_sample$verification_status <- as.factor(na_sample$verification_status)
levels(na_sample$verification_status) <- c("Non verif.", "Fonte verif.", "Verificato")
spineMiss(na_sample[, c("verification_status", "emp_length")])
title("emp_length mancante per verifica del reddito")

# boxplots paralleli: il reddito (in log) è diverso quando mancano altre variabili?
na_sample$log_annual_inc <- log(na_sample$annual_inc)
pbox(na_sample[, c("log_annual_inc", "tot_cur_bal", "bc_util", "revol_util")], pos = 1)
title("Log del reddito con e senza il dato")

### 3.4.4) Che tipo di mancanti sono? 
# emp_length: MCAR o MAR/MNAR ?
mar <- is.na(df$emp_length)
tapply(df$defaulted, mar, mean)       # insolvenza circa 0.13 (presente) vs 0.19 (mancante)
tapply(df$annual_inc, mar, median)     # reddito mediano circa 62000 vs 42000
round(prop.table(table(df$verification_status, mar), 2) * 100, 1) # tra i mancanti circa 77% "Verified"

# mths_since_: NA = "evento mai avvenuto"?
table(NA_delinq = is.na(df$mths_since_last_delinq), never_late = df$pct_tl_nvr_dlq == 100)
# circa il 97% dei NA ha pct_tl_nvr_dlq = 100 (nessun ritardo registrato)
table(NA_inq = is.na(df$mths_since_recent_inq), zero_inq = df$inq_last_6mths == 0)
# quasi tutti i NA hanno zero richieste di credito negli ultimi 6 mesi

# revol_util, bc_ : NA quando manca il saldo o le carte bancarie?
table(NA_revol = is.na(df$revol_util), zero_bal = df$revol_bal == 0)
table(NA_bc_util = is.na(df$bc_util), no_cards = df$total_bc_limit == 0)
table(NA_bc_open = is.na(df$bc_open_to_buy), no_cards = df$total_bc_limit == 0)
table(NA_bc_gt75 = is.na(df$percent_bc_gt_75), no_cards = df$total_bc_limit == 0)
# quasi tutti i NA ricadono nella cella TRUE

### 3.4.5) Trattamento dei NA non applicabili e MAR
# mths_since_*: recency (0 = mai successo;  1 = molto recente)
df$recency_delinq <- ifelse(is.na(df$mths_since_last_delinq), 0, 1 / (1 + df$mths_since_last_delinq))
df$recency_inq    <- ifelse(is.na(df$mths_since_recent_inq), 0, 1 / (1 + df$mths_since_recent_inq))
df$mths_since_last_delinq <- NULL
df$mths_since_recent_inq  <- NULL

# emp_length: il non dichiarare è già un'informazione -> nuova modalità
df$emp_length[is.na(df$emp_length)] <- "unknown"

# revol_util: NA con saldo revolving zero -> 0
df$revol_util[which(is.na(df$revol_util) & df$revol_bal == 0)] <- 0

# senza carte (total_bc_limit = 0): utilizzo, credito disponibile e quota oltre il 75% valgono 0
df$bc_util[which(is.na(df$bc_util) & df$total_bc_limit == 0)] <- 0
df$bc_open_to_buy[which(is.na(df$bc_open_to_buy) & df$total_bc_limit == 0)] <- 0
df$percent_bc_gt_75[which(is.na(df$percent_bc_gt_75) & df$total_bc_limit == 0)] <- 0

# casi strutturali: media dei saldi indefinita con saldo totale 0; nessun conto revolving
df$avg_cur_bal[which(is.na(df$avg_cur_bal) & df$tot_cur_bal == 0)] <- 0
df$mo_sin_old_rev_tl_op[which(is.na(df$mo_sin_old_rev_tl_op) & df$num_rev_accts == 0)] <- 0

# last_pymnt_d: nessuna rata regolare pagata -> uso la data di emissione
sel <- which(is.na(df$last_pymnt_d))
df$last_pymnt_d[sel] <- df$issue_d[sel]

# Controllo finale
sum(is.na(df))                 
names(which(colSums(is.na(df)) > 0)) 
sum(rowSums(is.na(df)) > 0)     # righe con NA


# 4) INTEGRAZIONE DEI DATI 
# I dati vengono da un unico archivio
# Controllo solo i tipi di variabile
table(sapply(df, class)) # numeric e character


# 5) DIVISIONE IN TRAINING E TEST SET (casuale 70/30)
df$issue_ym <- NULL # variabile di controllo, non serve più
set.seed(123)     # per rendere ripetibile la divisione
n <- nrow(df)
train_idx <- sample(1:n, size = round(0.7 * n))
train <- df[train_idx, ]
test  <- df[-train_idx, ]
dim(train)   
dim(test)   
round(prop.table(table(train$loan_status)) * 100, 2) 
round(prop.table(table(test$loan_status)) * 100, 2)  
# Da qui in poi verranno usati solo i dati del training.

# 6) PULIZIA - IMPUTAZIONE E OUTLIER 
## 6.1) Imputazione hot-deck dei MAR
# Non imputo con la media perchè riduce la varianza e distorce le relazioni
# Hot-deck sequenziale:
#  - dominio: home_ownership e verification_status (il donatore è nello stesso gruppo)
#  - ordinamento: annual_inc e loan_amnt (il donatore è il prestito più simile per reddito e importo)
# Il training è imputato con donatori del training, il test con donatori del test:
vars_hd <- names(which(colSums(is.na(train)) > 0))
vars_hd 

train0 <- train[, c("tot_cur_bal", "annual_inc")] # per controllare dopo
train <- hotdeck(train, variable = vars_hd,
                 domain_var = c("home_ownership", "verification_status"),
                 ord_var = c("annual_inc", "loan_amnt"),
                 imp_var = FALSE)
train <- as.data.frame(train)

# L'imputazione ha alterato la distribuzione o le relazioni? 
summary(train0$tot_cur_bal)
summary(train$tot_cur_bal)
sd(train0$tot_cur_bal, na.rm = TRUE)
sd(train$tot_cur_bal)
cor(train0$annual_inc, train0$tot_cur_bal, use = "complete.obs")
cor(train$annual_inc, train$tot_cur_bal)

vars_hd_test <- names(which(colSums(is.na(test)) > 0))
test <- hotdeck(test, variable = vars_hd_test,
                domain_var = c("home_ownership", "verification_status"),
                ord_var = c("annual_inc", "loan_amnt"),
                imp_var = FALSE)
test <- as.data.frame(test)

sum(is.na(train)) 
sum(is.na(test)) 
# se qualche NA resta, elimino quelle poche righe
if (sum(is.na(train)) > 0) train <- na.omit(train)
if (sum(is.na(test)) > 0)  test  <- na.omit(test)
nrow(train); nrow(test)

## 6.2) Valori anomali
# Guardo se questi outlier sono casi reali o errori.
par(mfrow = c(1, 2))
boxplot(train$annual_inc / 1000, main = "Reddito annuo", ylab = "Migliaia di dollari")
boxplot(log(train$annual_inc), main = "log Reddito annuo", ylab = "log del reddito")
par(mfrow = c(1, 1))
quantile(train$annual_inc, probs = c(0.5, 0.99, 0.999, 1))
# mediana circa 60000, p-99 circa 245000, p-99.9 circa 500000, massimo 6.1 milioni
# I redditi molto alti sono plausibili (insolvenza 8.1% sopra i 500000): non li elimino,
# ma limito le code estreme (winsorizzazione) alle soglie del p-99.9 calcolato SUL TRAINING.
var_cap <- c("annual_inc", "revol_bal", "tot_cur_bal", "total_rev_hi_lim", "avg_cur_bal",
             "bc_open_to_buy", "total_bc_limit", "tot_hi_cred_lim", "total_bal_ex_mort", "revol_util")
winsor <- sapply(train[, var_cap], quantile, probs = 0.999, names = FALSE)
winsor
sapply(var_cap, function(v) sum(train[[v]] > winsor[v])) # quante osservazioni vengono limitate (circa 215 osservazioni per variabile)

for (v in var_cap) {
  train[[v]] <- pmin(train[[v]], winsor[v])
  test[[v]]  <- pmin(test[[v]],  winsor[v])  # stessa soglia del training
}


# 7) TRASFORMAZIONE DEI DATI 
## 7.1) Nuovi attributi e variabili da sostituire
month_num <- function(x) as.integer(substr(x, 5, 8)) * 12 + match(substr(x, 1, 3), month.abb)
add_features <- function(x) {
  x$cr_hist_years <- (month_num(x$issue_d) - month_num(x$earliest_cr_line)) / 12   # anni di storia creditizia
  # rendimento cumulato lordo e netto (total_pymnt include già i recuperi; la commissione di recupero è un costo)
  x$gross_return <- (x$total_pymnt - x$funded_amnt) / x$funded_amnt
  x$net_return <- (x$total_pymnt - x$collection_recovery_fee - x$funded_amnt) / x$funded_amnt
  x$earliest_cr_line <- NULL
  x$funded_amnt <- NULL   # quasi identico a loan_amnt: non serve più dopo il calcolo del rendimento
  x
}

train <- add_features(train)
test  <- add_features(test)
summary(train$cr_hist_years)    
mean(train$gross_return)      

## 7.2) Variabili qualitative come fattori 
lev_emp <- c("unknown", "< 1 year", "1 year", "2 years", "3 years", "4 years", "5 years",
             "6 years", "7 years", "8 years", "9 years", "10+ years")
train$emp_length <- factor(train$emp_length, levels = lev_emp)
test$emp_length  <- factor(test$emp_length,  levels = lev_emp)

for (v in c("home_ownership", "verification_status", "purpose")) {
  var_levels <- sort(unique(train[[v]]))
  train[[v]] <- factor(train[[v]], levels = var_levels)
  test[[v]]  <- factor(test[[v]],  levels = var_levels)
}
train$grade <- factor(train$grade, levels = LETTERS[1:7])
test$grade  <- factor(test$grade,  levels = LETTERS[1:7])
train$loan_status <- factor(train$loan_status, levels = c("Fully Paid", "Charged Off"))
test$loan_status  <- factor(test$loan_status,  levels = c("Fully Paid", "Charged Off"))

# controllo se NA creati da modalità presenti solo nel test
sum(is.na(test[, c("emp_length", "home_ownership", "verification_status", "purpose", "grade")])) # 0

## 7.3) Logaritmo delle variabili monetarie molto asimmetriche
var_log <- c("annual_inc", "revol_bal", "tot_cur_bal", "total_rev_hi_lim", "avg_cur_bal",
             "bc_open_to_buy", "total_bc_limit", "tot_hi_cred_lim", "total_bal_ex_mort")
sapply(train[, var_log], skewness) #prima: alta asimmetria (da 2 a 5)

for (v in var_log) {
  train[[paste0("log_", v)]] <- log1p(train[[v]])
  train[[v]] <- NULL
  test[[paste0("log_", v)]] <- log1p(test[[v]])
  test[[v]] <- NULL
}
sapply(train[, paste0("log_", var_log)], skewness)
# dopo: tra circa -3.4 e 0.2 


# 8) RIDUZIONE DEI DATI 
# escludo le variabili quasi-duplicate
off_vars <- c("row_id", "int_rate", "funded_amnt", "total_pymnt", "collection_recovery_fee",
             "defaulted", "gross_return", "net_return")
var_num <- setdiff(names(train)[sapply(train, is.numeric)], off_vars)
length(var_num)

cm <- cor(train[, var_num])
corrplot(cm, method = "circle", order = "hclust", tl.cex = 0.5, tl.col = "black",
         title = "Correlazioni tra i predittori", mar = c(0, 0, 2, 0))

couples <- which(abs(cm) >= 0.90 & upper.tri(cm), arr.ind = TRUE)
data.frame(var1 = rownames(cm)[couples[, 1]],
           var2 = colnames(cm)[couples[, 2]],
           r = round(cm[couples], 2))

# Tengo log_tot_cur_bal e cr_hist_years; tolgo le variabili quasi duplicate
dropped_var <- c("log_avg_cur_bal", "log_tot_hi_cred_lim", "mo_sin_old_rev_tl_op")
train <- train[, !(names(train) %in% dropped_var)]
test  <- test[,  !(names(test)  %in% dropped_var)]
var_num <- setdiff(var_num, dropped_var)
length(var_num) 


# 9) STANDARDIZZAZIONE E CODIFICA DISGIUNTIVA 
## 9.1) Standardizzazione: media e deviazione standard calcolate sul TRAINING
avg <- sapply(train[, var_num], mean)
dev_std <- sapply(train[, var_num], sd)

train_z <- train
test_z  <- test
train_z[, var_num] <- scale(train[, var_num], center = avg, scale = dev_std)
test_z[, var_num]  <- scale(test[, var_num],  center = avg, scale = dev_std) # stessi parametri
round(colMeans(train_z[, var_num]), 3) 
round(colMeans(test_z[, var_num]), 3)  

## 9.2) Codifica disgiuntiva delle qualitative (n - 1 indicatori)
var_qual <- c("emp_length", "home_ownership", "verification_status", "purpose")
train_d <- dummy_cols(train_z, select_columns = var_qual,
                      remove_first_dummy = TRUE, remove_selected_columns = TRUE)
test_d  <- dummy_cols(test_z, select_columns = var_qual,
                      remove_first_dummy = TRUE, remove_selected_columns = TRUE)
setdiff(names(train_d), names(test_d)) 
setdiff(names(test_d), names(train_d)) 


# 10) DISCRETIZZAZIONE 
# servono solo a descrivere i profili, non vengono usate nell'MFA.
# Classi per quartili calcolati sul training, applicati al test.
class_labels <- c("low", "mid-low", "mid-high", "high")

q_dti <- quantile(train$dti, probs = c(0.25, 0.5, 0.75))
train$dti_class <- cut(train$dti, breaks = c(-Inf, q_dti, Inf), labels = class_labels)
test$dti_class  <- cut(test$dti,  breaks = c(-Inf, q_dti, Inf), labels = class_labels)

q_fico <- quantile(train$fico_score, probs = c(0.25, 0.5, 0.75))
train$fico_class <- cut(train$fico_score, breaks = c(-Inf, q_fico, Inf), labels = class_labels)
test$fico_class  <- cut(test$fico_score,  breaks = c(-Inf, q_fico, Inf), labels = class_labels)
table(train$dti_class)
round(prop.table(table(test$dti_class)) * 100, 1) # circa 25% per classe anche nel test
table(train$fico_class)


# 11) SALVATAGGIO 
dim(train) 
dim(test)  

# Parametri stimati sul training 
parameters <- list(winsor = winsor, avg = avg, dev_std = dev_std, q_dti = q_dti, q_fico = q_fico)

# creo e salvo i file
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

saveRDS(train, "data/processed/lc_train.rds")
saveRDS(test,  "data/processed/lc_test.rds")
saveRDS(train_z, "data/processed/lc_train_std.rds")
saveRDS(test_z,  "data/processed/lc_test_std.rds")
saveRDS(train_d, "data/processed/lc_train_dummy.rds")
saveRDS(test_d,  "data/processed/lc_test_dummy.rds")
saveRDS(parameters, "data/processed/parameters_training.rds")

write.csv(train, gzfile("data/processed/lc_train.csv.gz"), row.names = FALSE)
write.csv(test,  gzfile("data/processed/lc_test.csv.gz"),  row.names = FALSE)

# MFA - ANALISI FATTORIALE MULTIPLA

library(FactoMineR)

train_z <- readRDS("data/processed/lc_train_std.rds")
test_z  <- readRDS("data/processed/lc_test_std.rds")
dim(train_z); dim(test_z)   # 214466 e 91914 righe

# 1. STRUTTURA DEI DATI: I GRUPPI

#gruppi divisi per tema
# gruppi attivi: 
capacity    <- c("loan_amnt", "log_annual_inc", "dti")
history     <- c("fico_score", "cr_hist_years", "delinq_2yrs", "pub_rec", "pub_rec_bankruptcies",
                 "num_accts_ever_120_pd", "pct_tl_nvr_dlq", "recency_delinq")
recent      <- c("inq_last_6mths", "recency_inq", "acc_open_past_24mths",
                 "num_tl_op_past_12m", "mo_sin_rcnt_tl")
utilization <- c("revol_util", "bc_util", "percent_bc_gt_75", "log_revol_bal",
                 "log_tot_cur_bal", "log_total_bal_ex_mort", "log_total_rev_hi_lim",
                 "log_bc_open_to_buy", "log_total_bc_limit")
accounts    <- c("open_acc", "total_acc", "mort_acc", "num_actv_bc_tl", "num_actv_rev_tl",
                 "num_bc_sats", "num_bc_tl", "num_il_tl", "num_op_rev_tl", "num_rev_accts")

# gruppi supplementari:
profile     <- c("emp_length", "home_ownership", "verification_status", "purpose")
outcome_num <- c("int_rate", "gross_return", "net_return")
outcome_cat <- c("grade", "loan_status")

# variabile anno di emissione: controlla se un asse dipende dal blocco 2012 riempito con l'hot-deck
train_z$issue_year <- factor(substr(train_z$issue_d, 5, 8))
test_z$issue_year  <- factor(substr(test_z$issue_d, 5, 8), levels = levels(train_z$issue_year))
table(train_z$issue_year)  

all_vars <- c(capacity, history, recent, utilization, accounts,
              profile, outcome_num, outcome_cat, "issue_year")
length(all_vars) 


# 2. GRUPPI E INDIVIDUI SUPPLEMENTARI

# il test come individui supplementari: PROIEZIONE
X <- rbind(train_z[, all_vars], test_z[, all_vars])
row.names(X) <- c(train_z$row_id, test_z$row_id)
test_rows <- (nrow(train_z) + 1):nrow(X)

group <- c(length(capacity), length(history), length(recent), length(utilization),
           length(accounts), length(profile), length(outcome_num), length(outcome_cat), 1)
group   

name_group <- c("capacity", "history", "recent", "utilization", "accounts",
                "profile", "outcome_num", "outcome_cat", "year")


# 3. STANDARDIZZAZIONE

# si: unità diverse (dollari, punti FICO, conteggi, percentuali) -> type "s" (scaled)
# gruppi qualitativi -> type "n" (nominal)
type <- c("s", "s", "s", "s", "s", "n", "s", "n", "n")

# 4. ESECUZIONE MFA

res <- MFA(X,
           group = group,
           type  = type,
           ncp   = 8,
           name.group = name_group,
           num.group.sup = 6:9,
           ind.sup = test_rows,
           graph = FALSE)

# peso di ogni gruppo = 1 / primo autovalore della sua analisi separata
first_eig <- sapply(res$separate.analyses, function(x) x$eig[1, 1])
round(first_eig, 2)

# 5. QUANTE DIMENSIONI INTERPRETARE

round(res$eig, 2)
bp <- barplot(res$eig[, 2], names.arg = 1:nrow(res$eig), ylim = c(0, 20),
              col = c(rep("steelblue", 4), rep("grey", nrow(res$eig) - 4)),
              main = "Autovalori MFA", xlab = "Dimensione", ylab = "%")
text(bp, res$eig[, 2], labels = round(res$eig[, 2], 1), pos = 3, cex = 0.8)   # valore sopra ogni barra
# gomito dopo la 4a dimensione. Nell'MFA un autovalore è la somma dei legami (Lg)
# con i gruppi, ognuno al massimo 1: sopra 1 l'asse è comune a più gruppi.
# Le prime 4 superano 1, la 5a (0.77) è quasi solo del gruppo history
n_dim <- 4


# 6. INDIVIDUI E VARIABILI

summary(res, ncp = 4, nbelements = 10)

plot(res, choix = "var", select = "contrib 15", autoLab = "yes", title = "Dim.1 e Dim.2")
plot(res, choix = "var", select = "contrib 15", autoLab = "yes", axes = 3:4, title = "Dim.3 e Dim.4")
round(res$quanti.var$coord[, 1:n_dim], 2)

# tasso e rendimenti 
round(res$quanti.var.sup$coord[, 1:n_dim], 2)
# il tasso segue soprattutto la Dim.3

# modalità supplementari (grade, loan_status, anno, profile) senza i singoli prestiti
plot(res, choix = "ind", invisible = c("ind", "ind.sup"),
     title = "Modalità supplementari")
round(res$quali.var.sup$coord[, 1:n_dim], 2)

# individui: campione di 2.000 prestiti colorati per grade
set.seed(123)
show <- sample(rownames(res$ind$coord), 2000)
grade_show <- train_z$grade[match(show, train_z$row_id)]
plot(res$ind$coord[show, 1], res$ind$coord[show, 3], col = as.numeric(grade_show),
     pch = 20, cex = 0.5, xlab = "Dim 1", ylab = "Dim 3",
     main = "Prestiti per grade")
legend("topright", legend = LETTERS[1:7], col = 1:7, pch = 20, cex = 0.7)

# 7. STUDIO DEI GRUPPI

plot(res, choix = "group", title = "Rappresentazione dei gruppi")
round(res$group$coord[, 1:n_dim], 2)
round(res$group$contrib[, 1:n_dim], 1)
round(res$group$coord.sup[, 1:n_dim], 3)
# nessun asse è legato all'anno: l'hot-deck del 2012 non ha creato un asse suo

round(res$group$Lg, 2)
round(res$group$RV, 2)
# RV tra gruppi attivi bassi (max 0.23: capacity-utilization e
# utilization-accounts). Con MFA: utilization 0.64, accounts 0.52, capacity 0.51,
# history 0.51, recent 0.41

# 8. ANALISI PARZIALI
pa <- data.frame(res$partial.axes$coord[, 1:2])
pa$group <- sub("^Dim[0-9]+\\.", "", rownames(pa))                               # "Dim1.capacity" -> "capacity"
pa <- pa[pa$group %in% name_group[1:5] & grepl("^Dim[12]\\.", rownames(pa)), ]   # gruppi attivi, prime 2 dimensioni
nrow(pa)   # devono essere 10
group_cols <- c(capacity = "red", history = "darkgreen", recent = "blue", utilization = "purple", accounts = "orange")
plot(0, 0, type = "n", xlim = c(-1.1, 1.1), ylim = c(-1.1, 1.1), asp = 1,
     xlab = "Dim.1 (17,0%)", ylab = "Dim.2 (10,1%)", main = "Assi parziali dei gruppi attivi")
symbols(0, 0, circles = 1, inches = FALSE, add = TRUE)
abline(h = 0, v = 0, lty = 2)
arrows(0, 0, pa$Dim.1, pa$Dim.2, col = group_cols[pa$group], length = 0.08, lwd = 2)
text(pa$Dim.1, pa$Dim.2, rownames(pa), col = group_cols[pa$group], cex = 0.7, pos = 3)

# punti parziali di 3 prestiti
few <- c(show[grade_show == "A"][1], show[grade_show == "D"][1],
         as.character(train_z$row_id[train_z$grade == "G"][1])) 
few   
plot(res, choix = "ind", partial = few, select = few, unselect = 1,
     invisible = c("ind.sup", "quali.sup"), xlim = c(-8, 8), ylim = c(-8, 8),
     title = "Punti parziali di 3 prestiti")

round(res$inertia.ratio[1:n_dim], 2)
# RV bassi: i gruppi descrivono temi diversi


# 9. INDICI PER L'INTERPRETAZIONE

dd <- dimdesc(res, axes = 1:4)
head(dd$Dim.1$quanti, 6); tail(dd$Dim.1$quanti, 6)
head(dd$Dim.2$quanti, 6); tail(dd$Dim.2$quanti, 6)
head(dd$Dim.3$quanti, 6); tail(dd$Dim.3$quanti, 6)
head(dd$Dim.4$quanti, 6); tail(dd$Dim.4$quanti, 6)
dd$Dim.1$quali; dd$Dim.3$quali


# 10. PROIEZIONE DEL TEST E SALVATAGGIO

round(colMeans(res$ind$coord[, 1:n_dim]), 3)      
round(colMeans(res$ind.sup$coord[, 1:n_dim]), 3)  
round(apply(res$ind$coord[, 1:n_dim], 2, sd), 2)     
round(apply(res$ind.sup$coord[, 1:n_dim], 2, sd), 2) 

# Controllo mirato sul blocco 2012 riempito con l'hot-deck
coord <- res$ind$coord[, 1:n_dim]
block   <- train_z$imputed_block
y2012 <- train_z$issue_year == "2012"
sum(block)                                    
round(colMeans(coord[y2012 & block, ]), 2)    
round(colMeans(coord[y2012 & !block, ]), 2)   
round(apply(coord[block, ], 2, sd), 2)        
round(apply(coord[!block, ], 2, sd), 2)        
round(mean(train_z$defaulted[block]), 3)           
round(mean(train_z$defaulted[y2012 & !block]), 3)    

mfa_train <- data.frame(row_id = train_z$row_id, res$ind$coord[, 1:5])      
mfa_test  <- data.frame(row_id = test_z$row_id,  res$ind.sup$coord[, 1:5])

saveRDS(mfa_train, "data/processed/mfa_train.rds")   # input del clustering
saveRDS(mfa_test,  "data/processed/mfa_test.rds")
saveRDS(res$eig, "data/processed/mfa_eig.rds")

# contributi: nessun prestito deve dominare un asse
round(apply(res$ind$contrib[, 1:4], 2, max), 3)  

# distanza dal centro sulle 4 dimensioni, ognuna divisa per la sua deviazione standard
dist_score <- sqrt(rowSums(sweep(res$ind$coord[, 1:4]^2, 2, res$eig[1:4, 1], "/")))
round(quantile(dist_score, c(0.5, 0.99, 0.999)), 2) 

# i 10 più lontani
far <- names(sort(dist_score, decreasing = TRUE))[1:10]
train_z[match(far, train_z$row_id), c("delinq_2yrs", "recency_delinq", "num_accts_ever_120_pd", "loan_status")]


# CLUSTERING SULLE COORDINATE DELL'MFA 

library(FactoMineR)
library(factoextra)
library(cluster)
install.packages("mclust")
library(mclust)

mfa_train <- readRDS("data/processed/mfa_train.rds")
mfa_test  <- readRDS("data/processed/mfa_test.rds")
train     <- readRDS("data/processed/lc_train.rds")       # valori originali
test      <- readRDS("data/processed/lc_test.rds")
train_z   <- readRDS("data/processed/lc_train_std.rds")   # per l'analisi senza il blocco 2012

all(mfa_train$row_id == train$row_id)     
all(mfa_test$row_id == test$row_id)      
all(train_z$row_id == train$row_id)       
"Dim.5" %in% names(mfa_train)             

X_train <- as.matrix(mfa_train[, paste0("Dim.", 1:4)])
X_test  <- as.matrix(mfa_test[,  paste0("Dim.", 1:4)])
dim(X_train); dim(X_test)  

# 1. GERARCHICO DI WARD SU UN CAMPIONE

# su 214.466 prestiti la matrice delle distanze non entra in memoria
set.seed(123)
sample_idx <- sample(nrow(X_train), 5000)
X_sample <- X_train[sample_idx, ]

d_sample <- dist(X_sample, method = "euclidean")
hc_ward <- hclust(d_sample, method = "ward.D2")   # ward.D2 = criterio di Ward con distanze euclidee
plot(hc_ward, labels = FALSE, main = "Dendrogramma di Ward (campione di 5.000 prestiti)",
     xlab = "", sub = "", ylab = "Altezza")
rect.hclust(hc_ward, k = 5, border = "red")

# altezze delle ultime fusioni
barplot(sort(hc_ward$height, decreasing = TRUE)[1:15], names.arg = paste0(2:16, "-", 1:15),
        las = 2, cex.names = 0.8, col = c(rep("steelblue", 4), rep("grey", 11)),
        main = "Altezze delle ultime 15 fusioni (Ward)", ylab = "Altezza")
abline(v = 4.9, lty = 2)   # taglio: 5 gruppi
round(sort(hc_ward$height, decreasing = TRUE)[1:10], 1)

# 2. NUMERO DI GRUPPI CON GLI INDICI DEL K-MEANS

set.seed(123)
fviz_nbclust(X_sample, FUNcluster = kmeans, method = "wss", nstart = 50, k.max = 8)
set.seed(123)
fviz_nbclust(X_sample, FUNcluster = kmeans, method = "silhouette", nstart = 50, k.max = 8) +
  geom_vline(xintercept = 4, color = "red") +   
  labs(title = "Silhouette media per numero di gruppi",
       x = "Numero di gruppi", y = "Silhouette media")
# silhouette scende da 0.22 a 0.18

k <- 5

# 3. K-MEANS SU TUTTO IL TRAINING, PARTENDO DAI CENTRI DI WARD

ward_groups <- cutree(hc_ward, k = k)
start_centers <- as.matrix(aggregate(X_sample, by = list(ward_groups), FUN = mean)[, -1])

km_clus <- kmeans(X_train, centers = start_centers, iter.max = 100)
table(km_clus$cluster)
round(prop.table(table(km_clus$cluster)) * 100, 1)
round(km_clus$centers, 2)
round(km_clus$betweenss / km_clus$totss, 3)   # inerzia tra i gruppi / totale

# silhouette sul campione
sil_km <- silhouette(km_clus$cluster[sample_idx], d_sample)
round(mean(sil_km[, "sil_width"]), 3)            
round(mean(sil_km[, "sil_width"] < 0) * 100, 1)  
fviz_silhouette(sil_km) + labs(title = "Silhouette dei prestiti per gruppo", y = "Silhouette")

# stabilità: indice di Rand corretto (ARI), 1 = partizioni identiche, 0 = accordo casuale
# partenze casuali del k-means
set.seed(1)
km_random <- kmeans(X_train, centers = k, nstart = 10, iter.max = 100)
round(adjustedRandIndex(km_clus$cluster, km_random$cluster), 3)   

# altro campione per Ward
set.seed(2)
sample_idx2 <- sample(nrow(X_train), 5000)
hc_ward2 <- hclust(dist(X_train[sample_idx2, ]), method = "ward.D2")
start2 <- as.matrix(aggregate(X_train[sample_idx2, ], by = list(cutree(hc_ward2, k = k)), FUN = mean)[, -1])
km_ward2 <- kmeans(X_train, centers = start2, iter.max = 100)
round(adjustedRandIndex(km_clus$cluster, km_ward2$cluster), 3)   


# 4. ASSEGNAZIONE DEL TEST AL CENTRO PIÙ VICINO

dist_to_centers <- sapply(1:k, function(j) rowSums(sweep(X_test, 2, km_clus$centers[j, ])^2))
test_cluster <- apply(dist_to_centers, 1, which.min)
round(prop.table(table(test_cluster)) * 100, 1)


# 5. CARATTERIZZAZIONE DEI GRUPPI

# il test-value è corretto per le variabili illustrative (tasso, rendimenti,
# grade, loan_status, profilo); per le attive dà solo un ordinamento (lezione 6, p.66)
control_cols <- c("row_id", "defaulted", "issue_d", "total_pymnt",
                  "collection_recovery_fee", "last_pymnt_d", "imputed_block")
cluster_data <- data.frame(cluster = factor(km_clus$cluster),
                       train[, !(names(train) %in% control_cols)])
info_cluster <- catdes(cluster_data[sample_idx, ], num.var = 1)   # sul campione di 5.000: con tutti i prestiti alcuni test-value sono infiniti
info_cluster$quanti
info_cluster$category
plot.catdes(info_cluster, level = 0.05) 

# 6. PROFILI: TASSO, INSOLVENZA E RENDIMENTO PER GRUPPO

# rendimento pesato per il capitale: somma(rendimento x importo) / somma(importo)
# loan_amnt coincide con funded_amnt tranne in 14 prestiti del training: differenza < 0.001 punti
profile_table <- function(data, cl) {
  data.frame(
    n         = as.vector(table(cl)),
    share     = round(as.vector(prop.table(table(cl))) * 100, 1),
    int_rate  = round(tapply(data$int_rate, cl, mean), 2),
    default   = round(tapply(data$defaulted, cl, mean) * 100, 1),
    gross_ret = round(tapply(data$gross_return * data$loan_amnt, cl, sum) / tapply(data$loan_amnt, cl, sum) * 100, 1),
    net_ret   = round(tapply(data$net_return * data$loan_amnt, cl, sum) / tapply(data$loan_amnt, cl, sum) * 100, 1),
    grade_A   = round(tapply(data$grade == "A", cl, mean) * 100, 1),
    grade_EFG = round(tapply(data$grade %in% c("E", "F", "G"), cl, mean) * 100, 1))
}
profile_train <- profile_table(train, km_clus$cluster)
profile_test  <- profile_table(test, test_cluster)
profile_train
profile_test


# 7. ANALISI DI SENSIBILITÀ

# a) prestiti del blocco 2012 riempiti con l'hot-deck
round(tapply(train$imputed_block, km_clus$cluster, mean) * 100, 1)  
keep <- !train$imputed_block

# a1) gruppi fissi, profili senza blocco 2012
profile_table(train[keep, ], km_clus$cluster[keep])  

# a2) MFA e clustering senza blocco 2012
capacity    <- c("loan_amnt", "log_annual_inc", "dti")
history     <- c("fico_score", "cr_hist_years", "delinq_2yrs", "pub_rec", "pub_rec_bankruptcies",
                 "num_accts_ever_120_pd", "pct_tl_nvr_dlq", "recency_delinq")
recent      <- c("inq_last_6mths", "recency_inq", "acc_open_past_24mths", "num_tl_op_past_12m", "mo_sin_rcnt_tl")
utilization <- c("revol_util", "bc_util", "percent_bc_gt_75", "log_revol_bal", "log_tot_cur_bal",
                 "log_total_bal_ex_mort", "log_total_rev_hi_lim", "log_bc_open_to_buy", "log_total_bc_limit")
accounts    <- c("open_acc", "total_acc", "mort_acc", "num_actv_bc_tl", "num_actv_rev_tl",
                 "num_bc_sats", "num_bc_tl", "num_il_tl", "num_op_rev_tl", "num_rev_accts")

res_nb <- MFA(train_z[keep, c(capacity, history, recent, utilization, accounts)],
              group = c(3, 8, 5, 9, 10), type = rep("s", 5), ncp = 4, graph = FALSE)
X_nb <- res_nb$ind$coord
set.seed(123)
idx_nb <- sample(nrow(X_nb), 5000)
hc_nb <- hclust(dist(X_nb[idx_nb, ]), method = "ward.D2")
start_nb <- as.matrix(aggregate(X_nb[idx_nb, ], by = list(cutree(hc_nb, k = k)), FUN = mean)[, -1])
km_nb <- kmeans(X_nb, centers = start_nb, iter.max = 100)
round(adjustedRandIndex(km_clus$cluster[keep], km_nb$cluster), 3)   
profile_table(train[keep, ], km_nb$cluster)   

# b) quinta dimensione dell'MFA
X5 <- as.matrix(mfa_train[, paste0("Dim.", 1:5)])
X5_sample <- X5[sample_idx, ]
hc_ward5 <- hclust(dist(X5_sample), method = "ward.D2")
start5 <- as.matrix(aggregate(X5_sample, by = list(cutree(hc_ward5, k = k)), FUN = mean)[, -1])
km_5dim <- kmeans(X5, centers = start5, iter.max = 100)
table(km_clus$cluster, km_5dim$cluster)
round(adjustedRandIndex(km_clus$cluster, km_5dim$cluster), 3)   
profile_table(train, km_5dim$cluster)


# 8. SALVATAGGIO

cluster_train <- data.frame(row_id = mfa_train$row_id, cluster = factor(km_clus$cluster))
cluster_test  <- data.frame(row_id = mfa_test$row_id,  cluster = factor(test_cluster))
saveRDS(cluster_train, "data/processed/cluster_train.rds")
saveRDS(cluster_test,  "data/processed/cluster_test.rds")
saveRDS(km_clus$centers, "data/processed/cluster_centers.rds")
write.csv(profile_train, "data/processed/profile_train.csv")
write.csv(profile_test,  "data/processed/profile_test.csv")


# CART: PROBABILITÀ DI INSOLVENZA 

library(rpart)
library(rpart.plot)
library(pROC)
library(boot)

train <- readRDS("data/processed/lc_train.rds")
test  <- readRDS("data/processed/lc_test.rds")
cluster_train <- readRDS("data/processed/cluster_train.rds")
cluster_test  <- readRDS("data/processed/cluster_test.rds")

# gruppo di ogni prestito per row_id
cl_train <- cluster_train$cluster[match(train$row_id, cluster_train$row_id)]
cl       <- cluster_test$cluster[match(test$row_id, cluster_test$row_id)]
stopifnot(!anyNA(cl_train), !anyNA(cl))   

levels(train$loan_status)                 
round(prop.table(table(train$loan_status)) * 100, 1)   


# 1. PREDITTORI

# esclusi: tasso e grade, esiti, date e colonne di servizio
capacity    <- c("loan_amnt", "log_annual_inc", "dti")
history     <- c("fico_score", "cr_hist_years", "delinq_2yrs", "pub_rec", "pub_rec_bankruptcies",
                 "num_accts_ever_120_pd", "pct_tl_nvr_dlq", "recency_delinq")
recent      <- c("inq_last_6mths", "recency_inq", "acc_open_past_24mths", "num_tl_op_past_12m", "mo_sin_rcnt_tl")
utilization <- c("revol_util", "bc_util", "percent_bc_gt_75", "log_revol_bal", "log_tot_cur_bal",
                 "log_total_bal_ex_mort", "log_total_rev_hi_lim", "log_bc_open_to_buy", "log_total_bc_limit")
accounts    <- c("open_acc", "total_acc", "mort_acc", "num_actv_bc_tl", "num_actv_rev_tl",
                 "num_bc_sats", "num_bc_tl", "num_il_tl", "num_op_rev_tl", "num_rev_accts")
profile     <- c("emp_length", "home_ownership", "verification_status", "purpose")
predictors  <- c(capacity, history, recent, utilization, accounts, profile)
length(predictors)   

tree_data <- train[, c("loan_status", predictors)]


# 2. ALBERO AMPIO CON PRIORI BILANCIATE

# con il 13% di insolventi nessuna foglia supera il 50% di Charged Off:
# con costi uguali l'albero sarebbe la sola radice 
# Le priori 0.5/0.5 pesano un insolvente mancato circa 6.6 volte un falso allarme
set.seed(123)
tree_full <- rpart(loan_status ~ ., data = tree_data, method = "class",
                   parms = list(prior = c(0.5, 0.5), split = "gini"),
                   control = rpart.control(cp = 0.0005, minsplit = 1000, minbucket = 500, xval = 10))
# minbucket = 500: ogni foglia ha almeno 500 prestiti, così la sua quota di insolventi è stabile

printcp(tree_full)
par(mar = c(5, 4, 6, 2))
plotcp(tree_full)
title("Errore di cross-validation al variare di cp", line = 4)
par(mar = c(5, 4, 4, 2) + 0.1)

# 3. POTATURA CON LA REGOLA 1-SE 

cpt <- tree_full$cptable
min_row <- which.min(cpt[, "xerror"])
threshold_1se <- cpt[min_row, "xerror"] + cpt[min_row, "xstd"]
cp_1se <- cpt[which(cpt[, "xerror"] <= threshold_1se)[1], "CP"]
tree_final <- prune(tree_full, cp = cp_1se)

cpt[min_row, ]                                      # albero con l'errore minimo
sum(tree_final$frame$var == "<leaf>")               # foglie dell'albero scelto
round(tree_final$variable.importance / sum(tree_final$variable.importance) * 100, 1)
# primi posti: fico_score, log_annual_inc, acc_open_past_24mths, log_bc_open_to_buy


# albero piccolo (9 foglie)
cp_small <- cpt[which.min(abs(cpt[, "nsplit"] - 7)), "CP"]
tree_small <- prune(tree_full, cp = cp_small)
node_text <- function(x, labs, digits, varlen) {
  n  <- x$frame$n
  co <- x$frame$yval2[, 3]                       # prestiti Charged Off nel nodo
  paste0(round(co / n * 100, 1), "% insolventi\n", format(n, big.mark = ".", decimal.mark = ","), " prestiti")
}
rpart.plot(tree_small, node.fun = node_text, box.palette = "Reds", fallen.leaves = TRUE,
           main = "Albero potato a 9 foglie")

rpart.rules(tree_small, roundint = FALSE)                  # regole delle 9 foglie
leaf_small <- factor(tree_small$where)
round(cbind(n = table(leaf_small),
            default = tapply(train$defaulted, leaf_small, mean) * 100), 1)   # insolvenza reale per foglia


# 4. PROBABILITÀ DI INSOLVENZA SULLA SCALA REALE

# con le priori 0.5/0.5 le probabilità di rpart sono "bilanciate":
# la formula le riporta alla quota reale di insolventi del training
n_co <- sum(train$loan_status == "Charged Off")
n_fp <- sum(train$loan_status == "Fully Paid")
recalibrate <- function(p) { odds <- p / (1 - p) * n_co / n_fp; odds / (1 + odds) }

p_train <- recalibrate(predict(tree_final, train, type = "prob")[, "Charged Off"])
p_test  <- recalibrate(predict(tree_final, test,  type = "prob")[, "Charged Off"])
round(mean(p_train), 3)          
round(mean(p_test), 3)           
round(range(p_test), 3)          

# calibrazione per foglia sul test: ogni foglia ha una sua probabilità
leaf_test <- factor(round(p_test, 6))
calib <- data.frame(
  n         = as.vector(table(leaf_test)),
  predicted = round(tapply(p_test, leaf_test, mean) * 100, 1),
  observed  = round(tapply(test$defaulted, leaf_test, mean) * 100, 1))
calib
plot(calib$predicted, calib$observed, cex = sqrt(calib$n) / 20, xlim = c(4, 24), ylim = c(4, 24),
     xlab = "Probabilità prevista (%)", ylab = "Insolvenza osservata (%)",
     main = "Calibrazione per foglia")
abline(0, 1, lty = 2)
round(weighted.mean(abs(calib$predicted - calib$observed), calib$n), 2)
round(cor(calib$predicted, calib$observed), 2)

# 5. MISURE DI ASSESSMENT SUL TEST 

# a) curva ROC e AUC, con intervallo bootstrap
roc_cart <- roc(test$loan_status, p_test, levels = c("Fully Paid", "Charged Off"), direction = "<")
auc(roc_cart)                                            
ci.auc(roc_cart, method = "bootstrap", boot.n = 500)     


# riferimento: il tasso come punteggio di rischio
roc_rate <- roc(test$loan_status, test$int_rate, levels = c("Fully Paid", "Charged Off"), direction = "<")
auc(roc_rate)                                             
ci.auc(roc_rate, method = "bootstrap", boot.n = 500)      
plot(roc_cart, col = "blue", lwd = 2, legacy.axes = TRUE, asp = NA,
     main = "ROC: CART (dati del debitore) e tasso")
lines(roc_rate, col = "grey40", lwd = 2)
legend("bottomright", col = c("blue", "grey40"), lwd = 2,
       legend = c(paste0("CART, AUC ", round(auc(roc_cart), 3)), paste0("Tasso, AUC ", round(auc(roc_rate), 3))))

# insolvenza nelle foglie più rischiose rispetto alla media
top <- p_test >= quantile(p_test, 0.9)
round(mean(top) * 100, 1)                                      
round(mean(test$defaulted[top]) / mean(test$defaulted), 2)     

# b) matrice di confusione e misure a una soglia
assess <- function(prob, threshold) {
  obs  <- factor(test$loan_status, levels = c("Charged Off", "Fully Paid"))
  pred <- factor(ifelse(prob >= threshold, "Charged Off", "Fully Paid"), levels = c("Charged Off", "Fully Paid"))
  cm <- table(observed = obs, predicted = pred)
  TP <- cm[1, 1]; FN <- cm[1, 2]; FP <- cm[2, 1]; TN <- cm[2, 2]
  print(cm)
  round(c(accuracy    = (TP + TN) / sum(cm),
          recall = TP / (TP + FN),
          specificity = TN / (TN + FP),
          precision   = TP / (TP + FP),
          F1          = 2 * TP / (2 * TP + FP + FN)), 3)
}

# soglia dai costi economici: perdita su un Charged Off contro guadagno su un Fully Paid
gain_fp <- mean(train$gross_return[train$loan_status == "Fully Paid"])    
loss_co <- -mean(train$gross_return[train$loan_status == "Charged Off"])   
c_cost  <- gain_fp / (gain_fp + loss_co)  
round(c(gain_fp = gain_fp, loss_co = loss_co, c_cost = c_cost), 3)
sum(p_test >= c_cost)   

# soglia uguale alla quota di insolventi 
assess(p_test, n_co / (n_co + n_fp))
assess(p_test, 0.20)


# 6. RICONOSCIMENTO DEI PROFILI 

m_acc  <- tapply(train$acc_open_past_24mths, cl_train, mean)
m_bc   <- tapply(train$bc_util, cl_train, mean)
m_delq <- tapply(train$delinq_2yrs, cl_train, mean)
round(cbind(acc_open_24m = m_acc, bc_util = m_bc, delinq_2yrs = m_delq), 2)

many_new  <- names(which.max(m_acc))    # molti conti aperti di recente 
delays    <- names(which.max(m_delq))   # ritardi passati 
low_util <- names(which.min(m_bc))     # poco credito, carte poco usate 
heavy_use <- names(which.max(m_bc))     # fidi molto usati 
consolid  <- setdiff(levels(cl_train), c(many_new, delays, low_util, heavy_use))   # credito ampio e consolidato
stopifnot(length(unique(c(many_new, delays, low_util, heavy_use))) == 4, length(consolid) == 1)

profile_names <- setNames(c("Molti conti recenti", "Ritardi passati", "Poco credito, carte poco usate",
                            "Fidi molto usati", "Credito ampio e consolidato"),
                          c(many_new, delays, low_util
                            , heavy_use, consolid))


# 7. TABELLA FINALE PER PROFILO, SUL TEST (KDD 10)

final_table <- data.frame(
  profile   = profile_names[levels(cl)],
  n         = as.vector(table(cl)),
  int_rate  = round(tapply(test$int_rate, cl, mean), 1),
  pd_cart   = round(tapply(p_test, cl, mean) * 100, 1),
  default   = round(tapply(test$defaulted, cl, mean) * 100, 1),
  gross_ret = round(tapply(test$gross_return * test$loan_amnt, cl, sum) / tapply(test$loan_amnt, cl, sum) * 100, 1),
  row.names = levels(cl))
final_table

# 8. BOOTSTRAP SULLE DIFFERENZE TRA PROFILI 

boot_data <- data.frame(cluster = cl, ret = test$gross_return, amt = test$loan_amnt)

# rendimento pesato per il capitale di un profilo
ret_w <- function(d, k) sum(d$ret[d$cluster == k] * d$amt[d$cluster == k]) / sum(d$amt[d$cluster == k])

# differenza di rendimento tra due profili, ricalcolata su ogni campione bootstrap
fun_diff <- function(d, i, a, b) { db <- d[i, ]; ret_w(db, a) - ret_w(db, b) }

# molti conti recenti - fidi molto usati
set.seed(123456)
boot1 <- boot(boot_data, fun_diff, R = 2000, a = many_new, b = heavy_use)
boot1$t0 * 100
quantile(boot1$t, c(0.025, 0.975)) * 100

# poco credito, carte poco usate - credito ampio e consolidato
set.seed(123456)
boot2 <- boot(boot_data, fun_diff, R = 2000, a = low_util, b = consolid)
boot2$t0 * 100
quantile(boot2$t, c(0.025, 0.975)) * 100

# grafico delle due differenze in punti percentuali
plot_boot <- function(b, main_title) {
  diff_pt <- b$t * 100
  hist(diff_pt, breaks = 40, probability = TRUE, col = "lightblue", border = "white",
       xlim = c(min(diff_pt), 0.5), main = main_title, cex.main = 0.9,
       xlab = "Differenza di rendimento (punti)", ylab = "Densità")
  lines(density(diff_pt), lwd = 2)
  abline(v = quantile(diff_pt, c(0.025, 0.975)), col = "red", lwd = 2, lty = 2)
  abline(v = b$t0 * 100, col = "blue", lwd = 2)
  abline(v = 0, col = "grey40", lwd = 2)
}
par(mfrow = c(1, 2))
plot_boot(boot1, "Molti conti recenti - fidi molto usati")
plot_boot(boot2, "Poco credito - credito consolidato")
legend("topright", legend = c("Osservata", "Intervallo al 95%", "Zero"),
       col = c("blue", "red", "grey40"), lty = c(1, 2, 1), lwd = 2, cex = 0.7)
par(mfrow = c(1, 1))


# 9. SALVATAGGIO

saveRDS(tree_final, "data/processed/tree_final.rds")
saveRDS(data.frame(row_id = test$row_id, pd_cart = p_test), "data/processed/pd_test.rds")
write.csv(final_table, "data/processed/final_table.csv")

# 10) Tasso, insolvenza e rendimento per grado su tutti i prestiti
train <- readRDS("data/processed/lc_train.rds")
test  <- readRDS("data/processed/lc_test.rds")
grade_vars <- c("grade", "int_rate", "defaulted", "gross_return", "loan_amnt")
stopifnot(grade_vars %in% names(train), grade_vars %in% names(test))
all_loans <- rbind(train[, grade_vars], test[, grade_vars])
stopifnot(nrow(all_loans) == 306380, min(all_loans$loan_amnt) > 0)

weighted_return <- function(d) sum(d$gross_return * d$loan_amnt) / sum(d$loan_amnt) * 100

by_grade <- split(all_loans, all_loans$grade)
grade_table <- data.frame(
  n       = sapply(by_grade, nrow),
  rate    = sapply(by_grade, function(d) mean(d$int_rate)),
  default = sapply(by_grade, function(d) mean(d$defaulted)) * 100,
  ret     = sapply(by_grade, weighted_return),
  ret_sd  = sapply(by_grade, function(d) sd(d$gross_return)) * 100
)
round(grade_table, 2)

# intervallo bootstrap del rendimento in ogni grado
library(boot)
ret_stat <- function(d, idx) weighted_return(d[idx, ])
set.seed(123)
grade_ci <- t(sapply(by_grade, function(d) {
  b <- boot(d, ret_stat, R = 2000)
  quantile(b$t, c(0.025, 0.975))
}))
round(grade_ci, 1)
