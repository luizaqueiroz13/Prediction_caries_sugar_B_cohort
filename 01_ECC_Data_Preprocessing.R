# ECC outcome script

# ECC outcome preprocessing

# Load required packages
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
library(broom)
library(gtsummary)


# Disable scientific notation in R
options(scipen=999)

# Remove all objects from the environment
rm(list = ls())
gc()  # Release unused memory

# Enable parallel processing
cl <- makePSOCKcluster(8)
registerDoParallel(cl)


# Import the dataset
dados <- read_dta("data/Database.dta")

# Initial variable selection (exclude unrelated variables); 163 variables retained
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



# Recode 88, 99, and other special codes as NA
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
dados$refri <- na_if(dados$refri,9)  # 9 = Don't know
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


# Remove records with missing ECC outcome data
dados <- dados[which(!is.na(dados$ecc)),]


# Remove variables with more than 20% missing values, while retaining ECC
ecc <- dados[["ecc"]]

dados_filtrados <- dados[, which(colMeans(!is.na(dados)) >= 0.80 | names(dados) == "ecc")]
dados_filtrados$ecc <- ecc


# Remove variables with highly imbalanced classes
manter_atributo <- rep(TRUE,ncol(dados_filtrados))
for(i in 1:ncol(dados_filtrados))
{
  if( max(table(dados_filtrados[,i])/sum(table(dados_filtrados[,i])))>0.90 & colnames(dados_filtrados)[i]!="ecc")
  {
    manter_atributo[i] <- FALSE 
  }
}
dados_filtrados <- dados_filtrados[,manter_atributo]

# Recode categorical variables from 1/2 to 1/0
# 1 = Yes; 2 = No
# Apply the recoding to the selected variables
dados_filtrados <- dados_filtrados %>%
  dplyr::mutate(across(c(ecc,moracompp,morafilhop,ativremp,cervejag, refri, chocolate, hipertm,
                         hipertp, hiperth, gengiva, dente, reve1, reve2, reve3, reve4, reve5,
                         reve6, reve7, mos3, mos5, mos7), 
                       ~ dplyr::case_when(
                         . == 1 ~ 1,
                         . == 2 ~ 0,
                         TRUE ~ as.numeric(.)
                       )))



# Exclude selected variables
dados_filtrados$nicsmiss<- NULL
dados_filtrados$maeps4 <- NULL
dados_filtrados$tercilps4 <- NULL
dados_filtrados$chefe <- NULL
dados_filtrados$acucardia <- NULL
dados_filtrados$maecarie <- NULL
dados_filtrados$perioeke <- NULL
dados_filtrados$estagperiodontite <- NULL
dados_filtrados$refritotal <- NULL
dados_filtrados$maeps4ss <- NULL
dados_filtrados$bebidasmae2_cat <- NULL
dados_filtrados$bebidascat <- NULL
dados_filtrados$IdadeM <- NULL


# Check the number of missing values in each variable
colSums(is.na(dados_filtrados)) 


# Convert categorical variables to factors
dados_filtrados$ecc <- as.factor(dados_filtrados$ecc)
dados_filtrados$sitcong <- as.factor(dados_filtrados$sitcong)
dados_filtrados$moracompp <- as.factor(dados_filtrados$moracompp)
dados_filtrados$morafilhop <- as.factor(dados_filtrados$morafilhop)
dados_filtrados$ativremp <- as.factor(dados_filtrados$ativremp)
dados_filtrados$aguabeber <- as.factor(dados_filtrados$aguabeber)
dados_filtrados$chefep <- as.factor(dados_filtrados$chefep)
dados_filtrados$cervejag <- as.factor(dados_filtrados$cervejag)
dados_filtrados$refri <- as.factor(dados_filtrados$refri)
dados_filtrados$chocolate <- as.factor(dados_filtrados$chocolate)
dados_filtrados$hipertm <- as.factor(dados_filtrados$hipertm)
dados_filtrados$hiperth <- as.factor(dados_filtrados$hiperth)
dados_filtrados$sbucal <- as.factor(dados_filtrados$sbucal)
dados_filtrados$gengiva <- as.factor(dados_filtrados$gengiva)
dados_filtrados$dente <- as.factor(dados_filtrados$dente)
dados_filtrados[,19:25] <- lapply(dados_filtrados[,19:25], as.factor)  # Food-group variables
dados_filtrados[,28:41] <- lapply(dados_filtrados[,28:41], as.factor)  # PSS variables
dados_filtrados[,42:48] <- lapply(dados_filtrados[,42:48], as.factor)  # PSS variables
dados_filtrados[,49:74] <- lapply(dados_filtrados[,49:74], as.factor)  # MOS variables
dados_filtrados$tiparto <- as.factor(dados_filtrados$tiparto)
dados_filtrados$perioeke_dic <- as.factor(dados_filtrados$perioeke_dic)
dados_filtrados$periodontitis <- as.factor(dados_filtrados$periodontitis)
dados_filtrados[,91:95] <- lapply(dados_filtrados[,91:95], as.factor) 
dados_filtrados$cesareo <- as.factor(dados_filtrados$cesareo)
dados_filtrados$maepufa <- as.factor(dados_filtrados$maepufa)
dados_filtrados$Classe <- as.factor(dados_filtrados$Classe)
dados_filtrados$cariemae <- as.factor(dados_filtrados$cariemae)
dados_filtrados$IPV15 <- as.factor(dados_filtrados$IPV15)



dados_filtrados <- dados_filtrados %>%
  mutate(across(pss1:pss14, ~ as.numeric(as.character(.)))) %>% 
  mutate(pss_total = (pss1 + pss2 + pss3 + pss8 + pss11 + pss12 + pss14) +
           ((4 - pss4) + (4 - pss5) + (4 - pss6) + (4 - pss7) +
              (4 - pss9) + (4 - pss10) + (4 - pss13)))



# Categorize the score
# Low stress = 0–18
# Moderate stress = 19–25
# High stress = 26–56
dados_filtrados <- dados_filtrados %>% 
  mutate(pss_categoria = case_when(
    pss_total <= 18 ~ "1",
    pss_total <= 25 ~ "2",
    pss_total > 25 ~ "3"
  ))


# MOS variable (9–27)
dados_filtrados <- dados_filtrados %>%
  mutate(across(66:84, ~ as.numeric(as.character(.)))) %>% 
  mutate(moss_total = rowSums(across(66:84), na.rm = TRUE))


# Normalize the score to a 0–100 scale
dados_filtrados <- dados_filtrados %>% 
  mutate(moss_total_norm = (moss_total - min(moss_total, na.rm = TRUE)) /
           (max(moss_total, na.rm = TRUE) - min(moss_total, na.rm = TRUE))*100)

# Categorize the score
dados_filtrados <- dados_filtrados %>% 
  mutate(moss_categoria = case_when(
    moss_total_norm <= 50 ~ "1",
    moss_total_norm <= 74 ~ "2",
    moss_total_norm > 74 ~ "3"
  ))



# REVE variable
# Count the 'Yes' responses across the eight included questions
dados_filtrados <- dados_filtrados %>% 
  mutate(across(51:58, ~ as.numeric(as.character(.)))) %>% 
  mutate(reve_total = rowSums(dados_filtrados[,51:58] == "1", na.rm = TRUE))

# Categorize the score
dados_filtrados <- dados_filtrados %>% 
  mutate(reve_categoria = case_when(
    reve_total <= 2~ "1",
    reve_total <= 5 ~ "2",
    reve_total > 5 ~ "3"
  ))


# Categorize blockg4 and blockg14
# Sausage, hot dog, salami, or ice cream
dados_filtrados$blockg4 <- as.factor(dados_filtrados$blockg4)
dados_filtrados$blockg14 <- as.factor(dados_filtrados$blockg14)


dados_filtrados <- dados_filtrados %>%
  rowwise() %>%
  mutate(
    blockupf2 = case_when(
      any(c_across(c(blockg4, blockg14)) == 1, na.rm = TRUE) ~ 1,
      all(is.na(c_across(c(blockg4, blockg14)))) ~ NA_real_,
      all(c_across(c(blockg4, blockg14)) == 0, na.rm = TRUE) ~ 0
    )
  )%>%
  ungroup()

dados_filtrados$blockupf2 <- as.factor(dados_filtrados$blockupf2)


# Create the combined chocolate/soft drink variable (choc_soda)
dados_filtrados <- dados_filtrados %>%
  rowwise() %>%
  mutate(
    choc_soda = case_when(
      any(c_across(c(refri, chocolate)) == 1, na.rm = TRUE) ~ 1,
      all(is.na(c_across(c(refri, chocolate)))) ~ NA_real_,
      all(c_across(c(refri, chocolate)) == 0, na.rm = TRUE) ~ 0
    )
  )%>%
  ungroup()

dados_filtrados$choc_soda <- as.factor(dados_filtrados$choc_soda)


# Recode drinking water source categories
dados_filtrados <- dados_filtrados %>%
  mutate(
    aguabeber_new = case_when(
      aguabeber == 1 ~ "1",  # Piped water
      aguabeber == 2 ~ "2",  # Artesian well
      aguabeber %in% c(3, 5) ~ "3"  # Well/shallow well, other, or river
    )
  ) %>%
  mutate(aguabeber_new = factor(aguabeber_new, levels = c("1","2","3")))

dados_filtrados$aguabeber_new <- as.factor(dados_filtrados$aguabeber_new)

# Recode selected variables
dados_filtrados <- dados_filtrados %>%
  mutate(
    chefep_new = case_when(
      is.na(chefep) ~ NA_real_,
      chefep == 1 ~ 1,
      chefep == 2 ~ 2,
      TRUE ~ 3
    ),
    chefep_new = factor(chefep_new)
  )



# Convert maepufa to a binary variable
dados_filtrados <- dados_filtrados %>%
  mutate(maepufa_new = ifelse(maepufa == 0, 0, 1)) %>%
  mutate(maepufa_new = as.factor(maepufa_new))
