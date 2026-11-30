library(boot)
library(dplyr)

finaldata <- read.csv("./data/processed/final_data.csv", header = TRUE)

data2017 <- finaldata |>
  dplyr::filter(year == 2017) |>
  dplyr::filter(!is.na(maternal_mortality)) 
diff.mat <- median(data2017[data2017$armed_conflict == 1,]$maternal_mortality) - median(data2017[data2017$armed_conflict == 0,]$maternal_mortality)
getmeddiff <- function(data, indices) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data$maternal_mortality, sample_data$armed_conflict, FUN = median)
  meddiff <- group_meds[2] - group_meds[1]
  return(meddiff)
}
set.seed(2024)
bootout <- boot(data2017, statistic = getmeddiff, strata = data2017$armed_conflict, R = 1000)
bootout.mat <- bootout
bootci.mat <- boot.ci(boot.out = bootout, conf = 0.95, type = c("basic", "perc", "bca"))


data2017 <- finaldata |>
  dplyr::filter(year == 2017) |>
  dplyr::filter(!is.na(infant_mortality)) 
diff.inf <- median(data2017[data2017$armed_conflict == 1,]$infant_mortality) - median(data2017[data2017$armed_conflict == 0,]$infant_mortality)
getmeddiff <- function(data, indices) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data$infant_mortality, sample_data$armed_conflict, FUN = median)
  meddiff <- group_meds[2] - group_meds[1]
  return(meddiff)
}
set.seed(2024)
bootout <- boot(data2017, statistic = getmeddiff, strata = data2017$armed_conflict, R = 1000)
bootout.inf <- bootout
bootci.inf <- boot.ci(boot.out = bootout, conf = 0.95, type = c("basic", "perc", "bca"))


data2017 <- finaldata |>
  dplyr::filter(year == 2017) |>
  dplyr::filter(!is.na(under5_mortality)) 
diff.un5 <- median(data2017[data2017$armed_conflict == 1,]$under5_mortality) - median(data2017[data2017$armed_conflict == 0,]$under5_mortality)
getmeddiff <- function(data, indices) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data$under5_mortality, sample_data$armed_conflict, FUN = median)
  meddiff <- group_meds[2] - group_meds[1]
  return(meddiff)
}
set.seed(2024)
bootout <- boot(data2017, statistic = getmeddiff, strata = data2017$armed_conflict, R = 1000)
bootout.un5 <- bootout
bootci.un5 <- boot.ci(boot.out = bootout, conf = 0.95, type = c("basic", "perc", "bca"))

data2017 <- finaldata |>
  dplyr::filter(year == 2017) |>
  dplyr::filter(!is.na(neonatal_mortality)) 
diff.neo <- median(data2017[data2017$armed_conflict == 1,]$neonatal_mortality) - median(data2017[data2017$armed_conflict == 0,]$neonatal_mortality)
getmeddiff <- function(data, indices) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data$neonatal_mortality, sample_data$armed_conflict, FUN = median)
  meddiff <- group_meds[2] - group_meds[1]
  return(meddiff)
}
set.seed(2024)
bootout <- boot(data2017, statistic = getmeddiff, strata = data2017$armed_conflict, R = 1000)
bootout.neo <- bootout
bootci.neo <- boot.ci(boot.out = bootout, conf = 0.95, type = c("basic", "perc", "bca"))

Observed <- c(rep(diff.mat, 3),
              rep(diff.inf, 3),
              rep(diff.un5, 3),
              rep(diff.neo, 3))
Bootmed <- c(rep(bootout.mat$t0, 3),
             rep(bootout.inf$t0, 3),
             rep(bootout.un5$t0, 3),
             rep(bootout.neo$t0, 3))
BootCIs <- c(paste0("(", round(bootci.mat$basic[4],2), ", ", round(bootci.mat$basic[5],2), ")"),
             paste0("(", round(bootci.mat$percent[4],2), ", ", round(bootci.mat$percent[5],2), ")"),
             paste0("(", round(bootci.mat$bca[4],2), ", ", round(bootci.mat$bca[5],2), ")"),
             paste0("(", round(bootci.inf$basic[4],2), ", ", round(bootci.inf$basic[5],2), ")"),
             paste0("(", round(bootci.inf$percent[4],2), ", ", round(bootci.inf$percent[5],2), ")"),
             paste0("(", round(bootci.inf$bca[4],2), ", ", round(bootci.inf$bca[5],2), ")"),
             paste0("(", round(bootci.un5$basic[4],2), ", ", round(bootci.un5$basic[5],2), ")"),
             paste0("(", round(bootci.un5$percent[4],2), ", ", round(bootci.un5$percent[5],2), ")"),
             paste0("(", round(bootci.un5$bca[4],2), ", ", round(bootci.un5$bca[5],2), ")"),
             paste0("(", round(bootci.neo$basic[4],2), ", ", round(bootci.neo$basic[5],2), ")"),
             paste0("(", round(bootci.neo$percent[4],2), ", ", round(bootci.neo$percent[5],2), ")"),
             paste0("(", round(bootci.neo$bca[4],2), ", ", round(bootci.neo$bca[5],2), ")"))
outcome <- c("Maternal", "", "",
             "Infant", "", "",
             "Under 5", "", "",
             "Neonatal", "", "")
bootci.type <- rep(c("Basic", "Percentile", "BCa"), 4)
boot.table <- data.frame(Mortality = outcome,
                         ObsMed = Observed,
                         BootMed = Bootmed,
                         Boottype = bootci.type,
                         BootCIs = BootCIs)
write.table(boot.table, file = "./outputs/boottable.txt", row.names = FALSE)
             