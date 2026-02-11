# Replicate Chiu et al (2025) 
# Tables 2-4, A1

rm(list = ls())

##############################
# Table 2 Sample
##############################

# Sample Selection and Replicability of Qualified Articles
library(dplyr)
library(kableExtra)

#load manually collected data
data <- read.csv("metadata/universe.csv")
#create the Table
table2 <- kable(data, "latex", 
                booktabs = TRUE, 
                caption = "Sample Selection and Replicability of Qualified Articles", 
                align = c('c'), 
                digits = 1)
print(table2)

#Export the tex file
writeLines(table2, "tables/table2.tex")


##############################
# Table 3 Common Practice
##############################

library(readxl)
d <- read_xlsx("metadata/paper_summary.xlsx")
d$cat_2by2 <- ifelse(d$Category == "2by2", 1, 0)
d$cat_block <- ifelse(d$Category == "block", 1, 0)
d$cat_staggered <- ifelse(d$Category == "staggered", 1, 0)
d$cat_general<- ifelse(d$Category == "general", 1, 0)
d$outcome_binary <- 1 - d$outcome_continuous
d$plot_neither <- ifelse(d$plot_raw + d$plot_dynamic == 0, 1, 0)


# define function to summarize
summ <- function(var) {
  total_papers <- sum(is.na(d[, var]) == FALSE)
  num <- sum(d[, var]== TRUE, na.rm = TRUE)
  all <- num/total_papers
  percent <- num*100/total_papers
  out <- c(n = num, percent = percent)
  return(round(out, 1))
}

# Apply summ() to the variables defined above
out <- matrix(NA, 16, 2)
out[1, ] <- summ("DID_mention")
out[2, ] <- summ("Within_variation")
out[3, ] <- summ("cat_2by2")
out[4, ] <- summ("cat_block")
out[5, ] <- summ("cat_staggered")
out[6, ] <- summ("cat_general")
out[7, ] <- summ("outcome_continuous")
out[8, ] <- summ("outcome_binary")
out[9, ] <- summ("vce_cl")
out[10, ] <- summ("vce_bootstrap")
out[11, ] <- summ("spec_ldv")
out[12, ] <- summ("spec_hu_tr")
out[13, ] <- summ("spec_u_tr")
out[14, ] <- summ("plot_raw")
out[15, ] <- summ("plot_dynamic")
out[16, ] <- summ("plot_neither")

colnames(out) <- c("#papers", "pct")
rownames(out) <- c("Mention_DID", 
                   "Within-variation",
                   "Setting_2by2",
                   "Setting_multiperiod_block",
                   "Setting_staggered",
                   "Setting_general",
                   "Outcome_continuous",
                   "Outcome_binary",
                   "Cluster-robust-SE-or-PCSE", 
                   "Cluster-bootstrapped-procedures",
                   "Lagged-dependent_varibles", 
                   "Higher-than-Unit-level-time-trends", 
                   "Unit-specific linear time trends", 
                   "Group-average-outcomes",
                   "Event-study-plot",
                   "Neither")
print(out)

# Create LaTeX table
table3 <- kableExtra::kable(out, format = "latex", booktabs = TRUE, escape = FALSE)
print(table3)

#Export the tex file
writeLines(table3, "tables/table3.tex")


##############################
# Table 4 Summary of Findings
##############################

load("./output/summary.RData")
d[, c("Paper_Index", "F_p", "placebo_p", "Mbar_Placebo")]


# define metrics
d$ratio <- abs(d$fect/d$reported)
d$ratio_0.8 <- d$ratio < 0.8
d$ratio_0.5 <- d$ratio < 0.5
d$reject_F_p <- d$F_p < 0.05
d$reject_placebo <- d$placebo_p < 0.05
d$not_reject_twfe <- abs(d$z.reported) < 1.96 
d$not_reject_fect <- abs(d$z.fect) < 1.96
d$M_unrobust0 <- d$Mbar_Placebo < 1e-3
d$M_unrobust <- d$Mbar_Placebo < 0.5

# Mbar_Placebo
sum(is.na(d$Mbar_Placebo)) #7
d[, c("Paper_Index", "Mbar_Placebo", "M_unrobust")]
sum(d$M_unrobust0 == FALSE, na.rm = TRUE) # 21
sum(d$M_unrobust == FALSE, na.rm = TRUE) # 8 

# define function to summarize by journal
summ <- function(var) {
    n <- sum(is.na(d[, var]) == FALSE)
    n1 <- sum(d[, var]== TRUE, na.rm = TRUE)
    apsr <- mean(d[d$Journal == "APSR", var]== TRUE, na.rm = TRUE)
    ajps <- mean(d[d$Journal == "AJPS", var]== TRUE, na.rm = TRUE)
    jop <- mean(d[d$Journal == "JOP", var]== TRUE, na.rm = TRUE)
    all <- n1/n
    out <- c(apsr = apsr, ajps = ajps, jop = jop, all = all, n = n)
    return(out)
}

# Apply summ() to the variables defined above

## Table 4
out <- matrix(NA, 8, 5)
# estimates
out[1, ] <- summ("ratio_0.8")
out[2, ] <- summ("ratio_0.5")
# pretrend
out[3, ] <- summ("reject_F_p")
out[4, ] <- summ("reject_placebo")
# robustness
out[5, ] <- summ("not_reject_twfe")
out[6, ] <- summ("not_reject_fect")
out[7, ] <- summ("M_unrobust0")
out[8, ] <- summ("M_unrobust")

colnames(out) <- c("APSR", "AJPS", "JOP", "All", "n")
rownames(out) <- c("Ratio0.8", "Ratio0.5", "F-reject", "Placebo-reject", 
                   "TWFE-not-reject", "FEct-not-reject", 
                   "RR-not-reject (M = 0)", "RR-not-reject (M = 0.5)")
print(out)

out_formatted <- out
out_formatted <- format(out, nsmall = 2, digits = 2)  # 2 digits for other rows

# Create LaTeX table
table4 <- kableExtra::kable(out_formatted, format = "latex", booktabs = TRUE, escape = FALSE)
print(table4)

#Export the tex file
writeLines(table4, "tables/table4.tex")

#####################################
# Table A1 Full Summary of Findings
#####################################

load("./output/summary.RData")

out <- d[, c("Paper_Name", "Journal", "Subfield", "N", "T", "Obs", "Category", "Baseline_Model", "Mbar_Placebo")]
colnames(out) <- c("Paper", "Journal", "Subfield", "N", "T", "Obs", "Setting", "Specification", "Mbar")
out$ATT_sig <- ifelse(abs(d$z.fect) >= 1.96, 1, 0)
out$F_insig <- ifelse(d$F_p > 0.05, 1, 0)
out$F_insig[which(is.na(d$F_p))==TRUE] <- NA
out$Placebo_insig <- ifelse(d$placebo_p > 0.05, 1, 0)
out$Placebo_insig[which(is.na(d$Placebo_insig))==TRUE] <- NA
out$Carryover_insig <- ifelse(d$carryover_p > 0.05, 1, 0)
out$Carryover_insig[which(is.na(d$Carryover_insig))==TRUE] <- NA
# move Mbar to the end
out <- out[, c(setdiff(names(out), "Mbar"), "Mbar")]
out$Mbar <- round(out$Mbar, 2)


# Create LaTeX table
tableA1 <- kableExtra::kable(out, format = "latex", booktabs = TRUE, escape = FALSE)
print(tableA1)

#Export the tex file
writeLines(tableA1, "tables/tableA1.tex")

