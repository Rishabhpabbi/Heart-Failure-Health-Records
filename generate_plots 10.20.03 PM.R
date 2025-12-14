# ============================================
# HFCR Final Report - Plot Generation Script
# With "Number at Risk" Tables for KM Curves
# Using survminer package
# ============================================

# Load required libraries
library(survival)
library(survminer)  # For professional KM plots with risk tables
library(ggplot2)
library(dplyr)
library(randomForestSRC)

# Read the dataset
data <- read.csv("HFCR_dataset.csv", header = TRUE)

# Create survival object
surv_obj <- Surv(time = data$time, event = data$DEATH_EVENT)

# ============================================
# FIGURE 1: Overall Kaplan-Meier Survival Curve
# With Number at Risk Table
# ============================================
result.km <- survfit(Surv(time, DEATH_EVENT) ~ 1, data = data, conf.type = "log-log")

pdf("fig1_km_overall.pdf", width = 8, height = 7)
p1 <- ggsurvplot(result.km,
           data = data,
           conf.int = TRUE,
           conf.int.style = "ribbon",
           risk.table = TRUE,
           risk.table.col = "strata",
           risk.table.height = 0.2,
           risk.table.y.text = FALSE,
           tables.theme = theme_cleantable(),
           ggtheme = theme_bw(),
           palette = "darkblue",
           title = "Overall Kaplan-Meier Survival Curve\nHeart Failure Patients (N=299)",
           xlab = "Time (days)",
           ylab = "Survival Probability",
           legend = "none",
           surv.median.line = "hv",
           break.time.by = 50)
print(p1)
dev.off()

# ============================================
# FIGURE 2: Cumulative Hazard Function
# ============================================
pdf("fig2_cumhaz.pdf", width = 8, height = 6)
p2 <- ggsurvplot(result.km,
           data = data,
           fun = "cumhaz",
           conf.int = TRUE,
           ggtheme = theme_bw(),
           palette = "darkred",
           title = "Cumulative Hazard Function\nHeart Failure Clinical Records",
           xlab = "Time (days)",
           ylab = "Cumulative Hazard",
           legend = "none",
           break.time.by = 50)
print(p2)
dev.off()

# ============================================
# FIGURE 3: KM by Serum Creatinine
# With Number at Risk Table and p-value
# ============================================
data$creat_group <- ifelse(data$serum_creatinine <= 1.5,
                           "Normal (<=1.5 mg/dL)",
                           "Elevated (>1.5 mg/dL)")
km_creat <- survfit(surv_obj ~ creat_group, data = data)

pdf("fig3_km_creatinine.pdf", width = 9, height = 7)
p3 <- ggsurvplot(km_creat,
           data = data,
           pval = TRUE,
           pval.coord = c(10, 0.15),
           pval.size = 5,
           conf.int = TRUE,
           conf.int.alpha = 0.2,
           risk.table = TRUE,
           risk.table.col = "strata",
           risk.table.height = 0.25,
           risk.table.y.text.col = TRUE,
           risk.table.y.text = FALSE,
           tables.theme = theme_cleantable(),
           ggtheme = theme_bw(),
           palette = c("forestgreen", "red3"),
           title = "Survival Curves by Serum Creatinine Level",
           xlab = "Time (days)",
           ylab = "Survival Probability",
           legend.title = "Serum Creatinine",
           legend.labs = c("Elevated (>1.5)", "Normal (<=1.5)"),
           break.time.by = 50)
print(p3)
dev.off()

# ============================================
# FIGURE 4: KM by Ejection Fraction
# With Number at Risk Table and p-value
# ============================================
data$ef_group <- ifelse(data$ejection_fraction < 40, 
                        "Low EF (<40%)", 
                        "Normal EF (>=40%)")
km_ef <- survfit(surv_obj ~ ef_group, data = data)

pdf("fig4_km_ef.pdf", width = 9, height = 7)
p4 <- ggsurvplot(km_ef,
           data = data,
           pval = TRUE,
           pval.coord = c(10, 0.15),
           pval.size = 5,
           conf.int = TRUE,
           conf.int.alpha = 0.2,
           risk.table = TRUE,
           risk.table.col = "strata",
           risk.table.height = 0.25,
           risk.table.y.text.col = TRUE,
           risk.table.y.text = FALSE,
           tables.theme = theme_cleantable(),
           ggtheme = theme_bw(),
           palette = c("red3", "forestgreen"),
           title = "Survival Curves by Ejection Fraction",
           xlab = "Time (days)",
           ylab = "Survival Probability",
           legend.title = "Ejection Fraction",
           legend.labs = c("Low (<40%)", "Normal (>=40%)"),
           break.time.by = 50)
print(p4)
dev.off()

# ============================================
# FIGURE 5: KM by Age Group
# With Number at Risk Table and p-value
# ============================================
median_age <- median(data$age)
data$age_group <- ifelse(data$age <= median_age, 
                         paste0("<=", median_age, " years"),
                         paste0(">", median_age, " years"))
km_age <- survfit(surv_obj ~ age_group, data = data)

pdf("fig5_km_age.pdf", width = 9, height = 7)
p5 <- ggsurvplot(km_age,
           data = data,
           pval = TRUE,
           pval.coord = c(10, 0.15),
           pval.size = 5,
           conf.int = TRUE,
           conf.int.alpha = 0.2,
           risk.table = TRUE,
           risk.table.col = "strata",
           risk.table.height = 0.25,
           risk.table.y.text.col = TRUE,
           risk.table.y.text = FALSE,
           tables.theme = theme_cleantable(),
           ggtheme = theme_bw(),
           palette = c("blue", "red"),
           title = paste0("Survival Curves by Age (Median Split at ", median_age, " years)"),
           xlab = "Time (days)",
           ylab = "Survival Probability",
           legend.title = "Age Group",
           legend.labs = c(paste0("<=", median_age), paste0(">", median_age)),
           break.time.by = 50)
print(p5)
dev.off()

# ============================================
# FIGURE 6: KM by High Blood Pressure
# With Number at Risk Table and p-value
# ============================================
data$hbp_group <- ifelse(data$high_blood_pressure == 1, "Hypertension", "No Hypertension")
km_hbp <- survfit(surv_obj ~ hbp_group, data = data)

pdf("fig6_km_hbp.pdf", width = 9, height = 7)
p6 <- ggsurvplot(km_hbp,
           data = data,
           pval = TRUE,
           pval.coord = c(10, 0.15),
           pval.size = 5,
           conf.int = TRUE,
           conf.int.alpha = 0.2,
           risk.table = TRUE,
           risk.table.col = "strata",
           risk.table.height = 0.25,
           risk.table.y.text.col = TRUE,
           risk.table.y.text = FALSE,
           tables.theme = theme_cleantable(),
           ggtheme = theme_bw(),
           palette = c("red", "blue"),
           title = "Survival Curves by Hypertension Status",
           xlab = "Time (days)",
           ylab = "Survival Probability",
           legend.title = "Hypertension",
           legend.labs = c("Yes", "No"),
           break.time.by = 50)
print(p6)
dev.off()

# ============================================
# FIGURE 7: Forest Plot - Univariate Cox
# ============================================
HFCR_names <- c("age", "anaemia", "creatinine_phosphokinase", "diabetes",
                "ejection_fraction", "high_blood_pressure", "platelets",
                "serum_creatinine", "serum_sodium", "sex", "smoking")

results_list <- list()

for (covar in HFCR_names) {
  formula <- as.formula(paste("Surv(time, DEATH_EVENT) ~", covar))
  cox_fit <- coxph(formula, data = data)
  cox_summary <- summary(cox_fit)
  results_list[[covar]] <- data.frame(
    Covariate = covar,
    Beta = coef(cox_fit),
    SE = cox_summary$coefficients[, "se(coef)"],
    HR = exp(coef(cox_fit)),
    HR_Lower_95 = cox_summary$conf.int[, "lower .95"],
    HR_Upper_95 = cox_summary$conf.int[, "upper .95"],
    Z_value = cox_summary$coefficients[, "z"],
    P_value = cox_summary$coefficients[, "Pr(>|z|)"],
    Concordance = cox_summary$concordance["C"],
    stringsAsFactors = FALSE
  )
}

cox_results_table <- do.call(rbind, results_list)
rownames(cox_results_table) <- NULL

# Create forest plot
plot_data <- cox_results_table
plot_data$Significant <- plot_data$P_value < 0.05
plot_data <- plot_data[order(plot_data$P_value), ]
plot_data$Covariate <- factor(plot_data$Covariate, levels = plot_data$Covariate)

pdf("fig7_forest_univariate.pdf", width = 10, height = 7)
p7 <- ggplot(plot_data, aes(x = HR, y = Covariate, color = Significant)) +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = HR_Lower_95, xmax = HR_Upper_95), height = 0.2) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "red", linewidth = 1) +
  scale_color_manual(values = c("FALSE" = "gray50", "TRUE" = "darkblue"),
                     labels = c("Not Significant", "Significant (p<0.05)")) +
  scale_x_continuous(trans = "log10") +
  labs(title = "Univariate Cox Proportional Hazards Models",
       subtitle = "Heart Failure Clinical Records Dataset (N=299, Events=96)",
       x = "Hazard Ratio (95% CI) - Log Scale", y = "", color = "") +
  theme_bw() +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 14),
        axis.text.y = element_text(size = 11))
print(p7)
dev.off()

# ============================================
# FIGURE 8: Random Survival Forest Variable Importance
# ============================================
data_rsf <- data[, c("time", "DEATH_EVENT", HFCR_names)]

set.seed(123)
rsf_model <- rfsrc(Surv(time, DEATH_EVENT) ~ .,
                   data = data_rsf,
                   ntree = 1000,
                   importance = TRUE)

vimp <- rsf_model$importance
vimp_sorted <- sort(vimp, decreasing = TRUE)

vimp_df <- data.frame(
  Variable = factor(names(vimp_sorted), levels = rev(names(vimp_sorted))),
  Importance = vimp_sorted
)

pdf("fig8_rsf_importance.pdf", width = 9, height = 6)
p8 <- ggplot(vimp_df, aes(x = Importance, y = Variable)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(title = "Variable Importance from Random Survival Forest",
       subtitle = "Permutation-based importance (1000 trees)",
       x = "Importance", y = "") +
  theme_bw() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.y = element_text(size = 11))
print(p8)
dev.off()

# ============================================
# Fit Final Cox Model for Diagnostics
# ============================================
surv_obj <- Surv(time = data$time, event = data$DEATH_EVENT)

final_model <- coxph(surv_obj ~ age + log(ejection_fraction) + 
                     high_blood_pressure + serum_creatinine, data = data)

# ============================================
# FIGURE 9: Martingale Residuals
# ============================================
smoothSEcurve <- function(yy, xx) {
  xx.list <- min(xx) + ((0:100)/100) * (max(xx) - min(xx))
  yy.xx <- predict(loess(yy ~ xx), se = TRUE, newdata = data.frame(xx = xx.list))
  lines(yy.xx$fit ~ xx.list, lwd = 2, col = "blue")
  lines(yy.xx$fit - qt(0.975, yy.xx$df) * yy.xx$se.fit ~ xx.list, lty = 2, col = "blue")
  lines(yy.xx$fit + qt(0.975, yy.xx$df) * yy.xx$se.fit ~ xx.list, lty = 2, col = "blue")
}

rr_final <- residuals(final_model, type = "martingale")

pdf("fig9_martingale.pdf", width = 10, height = 8)
par(mfrow = c(2, 2))

plot(rr_final ~ data$age, main = "Martingale Residuals vs Age",
     xlab = "Age (years)", ylab = "Martingale Residuals", pch = 19, col = "gray40")
smoothSEcurve(rr_final, data$age)
abline(h = 0, col = "red", lty = 2, lwd = 2)

plot(rr_final ~ data$ejection_fraction, main = "Martingale Residuals vs Ejection Fraction",
     xlab = "Ejection Fraction (%)", ylab = "Martingale Residuals", pch = 19, col = "gray40")
smoothSEcurve(rr_final, data$ejection_fraction)
abline(h = 0, col = "red", lty = 2, lwd = 2)

plot(rr_final ~ data$serum_creatinine, main = "Martingale Residuals vs Serum Creatinine",
     xlab = "Serum Creatinine (mg/dL)", ylab = "Martingale Residuals", pch = 19, col = "gray40")
smoothSEcurve(rr_final, data$serum_creatinine)
abline(h = 0, col = "red", lty = 2, lwd = 2)

boxplot(rr_final ~ data$high_blood_pressure,
        main = "Martingale Residuals vs Hypertension",
        xlab = "Hypertension (0=No, 1=Yes)", ylab = "Martingale Residuals",
        col = c("lightblue", "lightcoral"))
abline(h = 0, col = "red", lty = 2, lwd = 2)

par(mfrow = c(1, 1))
dev.off()

# ============================================
# FIGURE 10: Deviance Residuals
# ============================================
dev_resid <- residuals(final_model, type = "deviance")

pdf("fig10_deviance.pdf", width = 9, height = 6)
plot(dev_resid, ylab = "Deviance Residuals", xlab = "Observation Index",
     main = "Deviance Residuals for Final Cox Model",
     pch = 19, col = ifelse(abs(dev_resid) > 2.5, "red", "gray40"))
abline(h = 0, col = "black", lwd = 2)
abline(h = c(-2.5, 2.5), col = "red", lty = 2, lwd = 1.5)
legend("topright", legend = c("Normal", "Influential (|r| > 2.5)"),
       col = c("gray40", "red"), pch = 19)

influential <- which(abs(dev_resid) > 2.5)
if(length(influential) > 0) {
  text(influential, dev_resid[influential], labels = influential, pos = 4, cex = 0.8, col = "red")
}
dev.off()

# ============================================
# FIGURE 11: Schoenfeld Residuals (PH Assumption)
# ============================================
pdf("fig11_schoenfeld.pdf", width = 10, height = 8)
par(mfrow = c(2, 2))
ph_test <- cox.zph(final_model, transform = "km")
plot(ph_test)
par(mfrow = c(1, 1))
dev.off()

# ============================================
# FIGURE 12: Boxplots by Survival Status
# ============================================
pdf("fig12_boxplots.pdf", width = 12, height = 8)
par(mfrow = c(2, 3))

key_vars <- c("age", "ejection_fraction", "serum_creatinine", 
              "serum_sodium", "creatinine_phosphokinase", "platelets")

for(var in key_vars) {
  boxplot(data[,var] ~ data$DEATH_EVENT,
          main = paste(var, "by Survival Status"),
          xlab = "Death Event (0=Survived, 1=Death)",
          ylab = var,
          col = c("lightgreen", "lightcoral"))
}
par(mfrow = c(1, 1))
dev.off()

# ============================================
# FIGURE 13: Correlation Heatmap
# ============================================
cor_vars <- c("age", "ejection_fraction", "serum_creatinine", 
              "serum_sodium", "creatinine_phosphokinase", "platelets", "time")
cor_matrix <- cor(data[, cor_vars], use = "complete.obs")
cor_matrix <- round(cor_matrix, 2)

pdf("fig13_correlation.pdf", width = 9, height = 8)
par(mar = c(6, 6, 4, 2))
image(1:ncol(cor_matrix), 1:nrow(cor_matrix), 
      t(cor_matrix)[, nrow(cor_matrix):1],
      col = colorRampPalette(c("blue", "white", "red"))(20),
      xlab = "", ylab = "",
      axes = FALSE,
      main = "Correlation Heatmap of Continuous Variables")
axis(1, at = 1:ncol(cor_matrix), labels = colnames(cor_matrix), las = 2)
axis(2, at = 1:nrow(cor_matrix), labels = rev(rownames(cor_matrix)), las = 2)
for(i in 1:nrow(cor_matrix)) {
  for(j in 1:ncol(cor_matrix)) {
    text(j, nrow(cor_matrix) - i + 1, cor_matrix[i, j], cex = 0.9)
  }
}
dev.off()

# ============================================
# Print Summary Information
# ============================================
cat("\n========================================\n")
cat("PROPORTIONAL HAZARDS TEST RESULTS\n")
cat("========================================\n\n")
print(ph_test)

cat("\n========================================\n")
cat("FINAL MODEL SUMMARY\n")
cat("========================================\n\n")
print(summary(final_model))

cat("\n========================================\n")
cat("FIGURES GENERATED\n")
cat("========================================\n")
cat("
fig1_km_overall.pdf        - Overall KM curve with risk table
fig2_cumhaz.pdf            - Cumulative hazard function
fig3_km_creatinine.pdf     - KM by serum creatinine with risk table & p-value
fig4_km_ef.pdf             - KM by ejection fraction with risk table & p-value
fig5_km_age.pdf            - KM by age group with risk table & p-value
fig6_km_hbp.pdf            - KM by hypertension with risk table & p-value
fig7_forest_univariate.pdf - Forest plot of univariate Cox HRs
fig8_rsf_importance.pdf    - Random Survival Forest variable importance
fig9_martingale.pdf        - Martingale residuals (functional form)
fig10_deviance.pdf         - Deviance residuals (outliers)
fig11_schoenfeld.pdf       - Schoenfeld residuals (PH assumption)
fig12_boxplots.pdf         - Boxplots by survival status
fig13_correlation.pdf      - Correlation heatmap
")

cat("\nAll plots generated successfully!\n")
cat("\nINSTRUCTIONS:\n")
cat("1. Place HFCR_dataset.csv in your working directory\n")
cat("2. Run this script: source('generate_plots.R')\n")
cat("3. Copy all PDF files to the same folder as the LaTeX file\n")
cat("4. In LaTeX, change \\usepackage[draft]{graphicx} to \\usepackage{graphicx}\n")
cat("5. Compile with pdflatex\n")
