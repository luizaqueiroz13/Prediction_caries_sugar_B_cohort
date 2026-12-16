
# SSB outcome script


# SSB outcome preprocessing

# -------------------- Load required packages -------------------- #
library(haven)
library(skimr)
library(dplyr)
library(foreign)
library(caret)
library(doParallel)
library(smotefamily)
library(ROSE)
library(Boruta)
library(pROC)
library(Metrics)
library(rpart)
library(rpart.plot)
library(shapviz)
library(fastshap)
library(xgboost)
library(randomForest)
library(MASS)
library(car)
library(gtsummary)
library(detectseparation)


# -------------------- Disable scientific notation -------------------- #
options(scipen=999)

# -------------------- Clear the R environment -------------------- #
rm(list = ls())
gc()  # Release unused memory

# -------------------- Enable parallel processing -------------------- #
cl <- makePSOCKcluster(8)
registerDoParallel(cl)


# -------------------- Import the dataset -------------------- #
dados <- read_dta("E:/R Studio/bancos/luiza16082024.dta")

# -------------------- Initial variable selection -------------------- #
dados <- dados %>% dplyr:: select(-c("lermae", "escolmae","maeestuda","pessoas", "moracomp","qtfilhos",
     "morafilho", "morafam", "qtfam", "ocupmae", "sexochefe", "ocupchefe", 
     "cerveja","diacerv1t", "qtcerv1t", "cerveja2t","diacerv2t", "rendaf", 
     "idcomp","qtcerv2t","diacerv3t", "qtcerv3t", 
     "cerveja3t", "vinho", "vinho1t", "vinho2t", "vinho3t", "dest",
     "dest1t", "habitofumo", "fumograv", "fumo1t", "fumo2t", "fumo3t",
     "fumodia", "hipert", "hipertgest", "mes1cpn", "qtcpn1t", "qtcpn2t", 
     "qtcpn3t", "f10", "f12", "f13", "f14",
     "f15", "f16", "f21", "g55_1","g55_2","g55_3","g55_4","g55_5","g55_6",
     "g55_7","g55_8","g55_9","g55_10","g55_11","g55_12","g55_13","g55_14",
     "g56_1","g56_2","g56_3","g56_4","g56_5","g56_6","g56_7","g56_8",
     "h16","cohort","_merge", "idmae", "idgest", "tercilrefri",
     "Gtacucar", "Epacucartotal", "bebidasmae2", "gacu", "Epacu",
     "fumo", "vezesalcho", "ipvcat", "tergordurasnew", "idadegcat",
     "Escol", "junkfood", "Occu", "alcool", "refricat",
     "chococat", "alchocat", "cariados", "Mcarie", "tercilmaecarie",
     "tercilnic", "TPS4SS", "carie", "Cariec", "MACROSS", "dperioss", 
     "dperio", "refritotalcat", "refritotalcat2", "REFRIC3", "REFRITM",
     "terrefri", "DICPERIO", "PERIOTRN", "nic", "dicnic", "NICTRUNC",
     "nic3", "perio3", "cariemaecat", "sang", "sangrou", "g1", "g2",
     "diabetesnasc", "diabgestnasc", "maepsoupi4", "maepsoupi4ss",
     "h1",  "h2" , "h3",  "h4" , "h5" , "h6",  "h7" , "h8" , "h9",  "h10", 
     "h11", "h12", "h13", "h14", "h15", "h16", "h17","lerg","escolg", "drogas",
     "maconha", "merla", "cocaina", "crack", "outras", "maconha1t", "merla1t","cocaina1t",
     "crack1t", "outras1t", "maconha4", "merla4", "cocaina4", "crack4"))                   




# -------------------- Recode special values as missing -------------------- #
dados$aguabeber <- na_if(dados$aguabeber,9)
dados$qtcervg <- na_if(dados$qtcervg,99)
dados$qtcervg <- na_if(dados$qtcervg, 88)
dados$diacervg <- na_if(dados$diacervg,8)
dados$diacervg <- na_if(dados$diacervg,9)
dados$qtfumop <- na_if(dados$qtfumop,88)
dados$qtfumop <- na_if(dados$qtfumop,99)
dados$diasrefri <- na_if(dados$diasrefri,8)
dados$diasrefri <- na_if(dados$diasrefri,9)
dados$vezesrefri <- na_if(dados$vezesrefri, 88)
dados$vezesrefri <- na_if(dados$vezesrefri, 99)
dados$diaschoco <- na_if(dados$diaschoco, 8)
dados$diaschoco <- na_if(dados$diaschoco, 9)
dados$vezeschoco <- na_if(dados$vezeschoco, 88)
dados$vezeschoco <- na_if(dados$vezeschoco, 99)
dados$qtfebre <- na_if(dados$qtfebre, 88)
dados$qtfebre <- na_if(dados$qtfebre,99)
dados$qtfilhosp <- na_if(dados$qtfilhosp, 88)
dados$ocupg <- na_if(dados$ocupg,88)
dados$relacaop <- na_if(dados$relacaop,8)
dados$chefep <- na_if(dados$chefep,99)
dados$refri <- na_if(dados$refri,9) # 9 = Do not know
dados$chocolate <- na_if(dados$chocolate,9)
dados$qtcpn1tp <- na_if(dados$qtcpn1tp,99)
dados$qtcpn1tp <- na_if(dados$qtcpn1tp,88)
dados$hipertf <- na_if(dados$hipertf,9)
dados$hipertm <- na_if(dados$hipertm, 9)
dados$hipertmg <- na_if(dados$hipertmg, 9)
dados$hipertg <- na_if(dados$hipertg,9)
dados$hipertp <- na_if(dados$hipertp,9)
dados$hiperth <- na_if(dados$hiperth,9)
dados$sbucal <- na_if(dados$sbucal,9)
dados$dente <- na_if(dados$dente,9)
dados$dentista <- na_if(dados$dentista,9)
dados$mos8 <- na_if(dados$mos8,8)
dados$mos22 <- na_if(dados$mos22,7)
dados$mos23 <- na_if(dados$mos23,7)
dados$mos24 <- na_if(dados$mos24,7)
dados$mos25 <- na_if(dados$mos25,7)
dados$mos26 <- na_if(dados$mos26,7)
dados$mos27 <- na_if(dados$mos27,7)
dados$chefe <- na_if(dados$chefe,99)
dados$qtfumo <- na_if(dados$qtfumo,99)
dados$qtfumo <- na_if(dados$qtfumo,88)
dados$diabetes <- na_if(dados$diabetes,9)
dados$diabgest <- na_if(dados$diabgest,9)
dados$qtfebre <- na_if(dados$qtfebre,99)
dados$peso <- na_if(dados$peso,9999)
dados$pgordura <- na_if(dados$pgordura,999)
dados$mos1 <- na_if(dados$mos1,77)
dados$mos1 <- na_if(dados$mos1,99)
dados$mos2 <- na_if(dados$mos2,77)
dados$mos2 <- na_if(dados$mos2,99)
dados$reve1 <- na_if(dados$reve1,7)
dados$reve2 <- na_if(dados$reve2,7)
dados$reve3 <- na_if(dados$reve3,7)
dados$reve4 <- na_if(dados$reve4,7)
dados$reve5 <- na_if(dados$reve5,7)
dados$reve6 <- na_if(dados$reve6,7)
dados$reve7 <- na_if(dados$reve7,7)
dados$reve8 <- na_if(dados$reve8,7)
dados$rendafp <- na_if(dados$rendafp,99999)


# -------------------- Exclude observations with missing SSB outcome -------------------- #
dados <- dados[which(!is.na(dados$SSBcriasemana)),]

# -------------------- Dichotomize the SSB outcome -------------------- #
dados$SSBcriasemana <- ifelse(dados$SSBcriasemana > 0 ,1, 0)

# -------------------- Remove variables with more than 20% missing values -------------------- #
dados <- dados[, which(colMeans(!is.na(dados)) >= 0.80)]

# -------------------- Remove variables with highly imbalanced classes -------------------- #
manter_atributo <- rep(TRUE,ncol(dados))
for(i in 1:ncol(dados))
{
  if( max(table(dados[,i])/sum(table(dados[,i])))>0.90 & colnames(dados)[i]!="SSBcriasemana")
  {
    manter_atributo[i] <- FALSE
  }
}
dados <- dados[,manter_atributo]


# -------------------- Recode selected categorical variables from 1/2 to 1/0 -------------------- #
# Apply the recoding to the selected variables.
dados_dummy <- dados %>%
  dplyr::mutate(across(c(moracompp,morafilhop,ativremp,cervejag, refri, chocolate, hipertm,
                         hipertp, hiperth, gengiva, dente, reve1, reve2, reve3, reve4, reve5,
                         reve6, reve7, mos3, mos5, mos7), 
                       ~ dplyr::case_when(
                         . == 1 ~ 1,
                         . == 2 ~ 0,
                         TRUE ~ as.numeric(.)
                       )))



# -------------------- Exclude selected variables -------------------- #
dados_dummy$nicsmiss<- NULL
#dados_dummy$rendafp <- NULL
dados_dummy$hipertp <- NULL
dados_dummy$maeps4 <- NULL
dados_dummy$tercilps4 <- NULL
dados_dummy$chefe <- NULL
dados_dummy$acucardia <- NULL
dados_dummy$maecarie <- NULL
dados_dummy$perioeke <- NULL
dados_dummy$estagperiodontite <- NULL
dados_dummy$refritotal <- NULL
dados_dummy$maeps4ss <- NULL
dados_dummy$bebidasmae2_cat <- NULL
dados_dummy$bebidascat <- NULL
dados_dummy$IdadeM <- NULL
dados_dummy$hiperth <- NULL
dados_dummy$hipertm <- NULL


# -------------------- Check missing values -------------------- #
colSums(is.na(dados_dummy)) 


# -------------------- Convert categorical variables to factors -------------------- #

# Convert categorical variables to factors.
dados_dummy$sitcong <- as.factor(dados_dummy$sitcong)
dados_dummy$moracompp <- as.factor(dados_dummy$moracompp)
dados_dummy$morafilhop <- as.factor(dados_dummy$morafilhop)
dados_dummy$ativremp <- as.factor(dados_dummy$ativremp)
dados_dummy$aguabeber <- as.factor(dados_dummy$aguabeber)
dados_dummy$chefep <- as.factor(dados_dummy$chefep)
dados_dummy$cervejag <- as.factor(dados_dummy$cervejag)
dados_dummy$refri <- as.factor(dados_dummy$refri)
dados_dummy$chocolate <- as.factor(dados_dummy$chocolate)
dados_dummy$sbucal <- as.factor(dados_dummy$sbucal)
dados_dummy$gengiva <- as.factor(dados_dummy$gengiva)
dados_dummy$dente <- as.factor(dados_dummy$dente)
dados_dummy[,17:23] <- lapply(dados_dummy[,17:23], as.factor) # Food-group variables
dados_dummy[,26:39] <- lapply(dados_dummy[,26:39], as.factor) # PSS variables
dados_dummy[,40:46] <- lapply(dados_dummy[,40:46], as.factor) # REVE variables
dados_dummy[,47:72] <- lapply(dados_dummy[,47:72], as.factor) # MOS variables
dados_dummy$tiparto <- as.factor(dados_dummy$tiparto)
dados_dummy$perioeke_dic <- as.factor(dados_dummy$perioeke_dic)
dados_dummy$periodontitis <- as.factor(dados_dummy$periodontitis)
#dados_dummy[,91:95] <- lapply(dados_dummy[,91:95], as.factor) 
dados_dummy$cesareo <- as.factor(dados_dummy$cesareo)
dados_dummy$maepufa <- as.factor(dados_dummy$maepufa)
dados_dummy$Classe <- as.factor(dados_dummy$Classe)
dados_dummy$cariemae <- as.factor(dados_dummy$cariemae)
dados_dummy$IPV15 <- as.factor(dados_dummy$IPV15)


# -------------------- Recode MOS, REVE, and PSS variables -------------------- #

# -------------------- Recode MOS, REVE, and PSS variables -------------------- #
# PSS variable

# Reverse-coded items: 4, 5, 6, 7, 9, 10, and 13; these must be numeric.
dados_dummy <- dados_dummy %>%
  mutate(across(pss1:pss14, ~ as.numeric(as.character(.)))) %>% 
  mutate(pss_total = (pss1 + pss2 + pss3 + pss8 + pss11 + pss12 + pss14) +
           ((4 - pss4) + (4 - pss5) + (4 - pss6) + (4 - pss7) +
              (4 - pss9) + (4 - pss10) + (4 - pss13)))


# Categorize the PSS score.
# Low stress = 0–18
# Moderate stress = 19–25
# High stress = 26–56

dados_dummy <- dados_dummy %>% 
  mutate(pss_categoria = case_when(
    pss_total <= 18 ~ "1",
    pss_total <= 25 ~ "2",
    pss_total > 25 ~ "3"
  ))


# MOS variable (range: 9–27)
# Sum all items.
dados_dummy <- dados_dummy %>%
  mutate(across(54:72, ~ as.numeric(as.character(.)))) %>% 
  mutate(moss_total = rowSums(across(54:72), na.rm = TRUE))


# Normalize the score to a 0–100 scale.
dados_dummy <- dados_dummy %>% 
  mutate(moss_total_norm = (moss_total - min(moss_total, na.rm = TRUE)) /
           (max(moss_total, na.rm = TRUE) - min(moss_total, na.rm = TRUE))*100)

# Categorize the normalized score.
dados_dummy <- dados_dummy %>% 
  mutate(moss_categoria = case_when(
    moss_total_norm <= 50 ~ "1",
    moss_total_norm <= 74 ~ "2",
    moss_total_norm > 74 ~ "3"
  ))


# REVE variable
# Count the 'Yes' responses across the 16 questions.
dados_dummy <- dados_dummy %>% 
  mutate(across(40:46, ~ as.numeric(as.character(.)))) %>% 
  mutate(reve_total = rowSums(dados_dummy[,40:46] == "1", na.rm = TRUE))

# Categorize the REVE score.
dados_dummy <- dados_dummy %>% 
  mutate(reve_categoria = case_when(
    reve_total <= 2~ "1",
    reve_total <= 5 ~ "2",
    reve_total > 5 ~ "3"
  ))


# Convert the categorized variables to ordered factors.
dados_dummy$pss_categoria <- factor(dados_dummy$pss_categoria, 
                                    levels = c("1", "2", "3"), 
                                    ordered = TRUE)

dados_dummy$moss_categoria <- factor(dados_dummy$moss_categoria, 
                                    levels = c("1", "2", "3"), 
                                    ordered = TRUE)

dados_dummy$reve_categoria <- factor(dados_dummy$reve_categoria, 
                                     levels = c("1", "2", "3"), 
                                     ordered = TRUE)


# dados_dummy$qtcpn1tp <- factor(dados_dummy$qtcpn1tp,
#                              levels = c("0", "1", "2", "3", "4", "5"),
#                              ordered = TRUE)





# -------------------- Create derived dietary variables -------------------- #

# Categorize blockg4 and blockg14.
# Sausage, hot dog, salami, or ice cream.
dados_dummy <- dados_dummy %>%
  rowwise() %>%
  mutate(
    blockupf2 = case_when(
      any(c_across(c(blockg4, blockg14)) == 1, na.rm = TRUE) ~ 1,
      all(is.na(c_across(c(blockg4, blockg14)))) ~ NA_real_,
      all(c_across(c(blockg4, blockg14)) == 0, na.rm = TRUE) ~ 0
    )
  )%>%
  ungroup()

# Create the combined chocolate/soft drink variable (choc_soda).
dados_dummy <- dados_dummy %>%
  rowwise() %>%
  mutate(
    choc_soda = case_when(
      any(c_across(c(refri, chocolate)) == 1, na.rm = TRUE) ~ 1,
      all(is.na(c_across(c(refri, chocolate)))) ~ NA_real_,
      all(c_across(c(refri, chocolate)) == 0, na.rm = TRUE) ~ 0
    )
  )%>%
  ungroup()


# Recode drinking water source categories.
dados_dummy <- dados_dummy %>%
  mutate(
    aguabeber = case_when(
      aguabeber == 1 ~ "1",
      aguabeber == 2 ~ "2",
      aguabeber %in% c(3, 5) ~ "3"
    )
  ) %>%
  mutate(aguabeber = factor(aguabeber, levels = c("1","2","3")))


# -------------------- Recode selected variables -------------------- #
# Household head (chefep).
dados_dummy <- dados_dummy %>%
  mutate(
    chefep_new = case_when(
      chefep == 1 ~ 1, # Mother is the household head
      chefep == 2 ~ 2, # Partner is the household head
      TRUE ~ 3  # Other household member is the head
    )
  ) %>%
  mutate(
    chefep_new = factor(chefep_new)   # Convert to a factor with levels 1, 2, and 3
  )

# Convert maepufa to a binary variable.
dados_dummy <- dados_dummy %>%
  mutate(maepufa_new = ifelse(maepufa == 0, 0, 1)) %>%
  mutate(maepufa_new = as.factor(maepufa_new))
