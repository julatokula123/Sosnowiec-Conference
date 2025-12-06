# pakiety
library(dplyr)
library(knitr)


ssvs <- c("SSVS1_wladza","SSVS2_osiagniecia","SSVS3_hedonizm",
          "SSVS4_stymulacja","SSVS5_kierowanie_soba","SSVS6_uniwersalizm",
          "SSVS7_zyczliwosc","SSVS8_tradycja","SSVS9_przystosowanie",
          "SSVS10_bezpieczenstwo")

df <- BAZA_MATKA_warto_C5_9Bci_porno_2

# ipsatisation
df <- df %>%
  filter(!is.na(płeć_r)) %>% 
  mutate(SSVS_mean = rowMeans(across(all_of(ssvs)), na.rm = TRUE)) %>%
  mutate(across(all_of(ssvs), ~ . - SSVS_mean, .names = "ips_{col}")) %>%
  select(-SSVS_mean)

# lista ipsatyzowanych zmiennych
ips_vars <- paste0("ips_", ssvs)

# cor by gend
cor_by_gender <- function(data, gender_value, gender_label){
  subdata <- data %>% filter(płeć_r == gender_value)
  
  cor_results <- sapply(ips_vars, function(x)
    cor(subdata[[x]], subdata$CPC_SUMA, use = "pairwise.complete.obs"))
  
  cor_df <- data.frame(
    Płeć = gender_label,
    Zmienna = ips_vars,
    r = round(cor_results, 3)
  )
  return(cor_df)
}


cor_kobiety <- cor_by_gender(df, 1, "Kobiety")
cor_mezczyzni <- cor_by_gender(df, 2, "Mężczyźni")


cor_all <- bind_rows(cor_kobiety, cor_mezczyzni)


kbl(cor_all, caption = "Korelacje CPC_SUMA z ipsatyzowanymi wartościami SSVS w podziale na płeć")
