# Load the data
file_path <- "C:/Users/sgvij/Downloads/DDM_Analysis_Data.csv" 
df <- read.csv(file_path)
summary(df)

df$Instrument <- as.factor(df$Instrument)
df$Model <- as.factor(df$Model)
df$responseId <- as.factor(df$ResponseId)

# check if data is balanced
print("Cross Tabulation (Count of observations)")
cross_tab <- table(df$Instrument, df$Model)
print(cross_tab)

# Check balance
is_balanced <- all(cross_tab == cross_tab[1,1])
if(is_balanced) {
  print("Data is BALANCED.")
} else {
  print("Data is UNBALANCED.")
}

print("--- Group Means by Model ---")
aggregate(Score ~ Model, data = df, FUN = mean)


# INDEPENDENT ANOVA & RESIDUALS
print("Independent ANOVA Results")
anova_model <- aov(Score ~ Model, data = df)
summary(anova_model)

print("Histogram of Residual")
residuals_data <- residuals(anova_model)
hist(residuals_data, 
     main = "Histogram of Model Residuals", 
     xlab = "Residuals", 
     col = "lightblue")


# POST HOC TESTS (Pairwise)
print("Tukey HSD Post-Hoc Test")
tukey_result <- TukeyHSD(anova_model)
print(tukey_result)

print("Independent T-Test Matrix (Pairwise)")
pairwise_matrix <- pairwise.t.test(df$Score, df$Model, 
                                   p.adjust.method = "bonferroni")
print(pairwise_matrix)


# WITHIN-SUBJECT ANOVA (Repeated Measures)

rm_anova <- aov(Score ~ Model + Error(ResponseId), data = df)
print(summary(rm_anova))
    
