# 99_versions.R | package versions, hardware and sessionInfo
pk <- c("survey", "glmnet", "ranger", "xgboost", "lightgbm", "lme4", "metafor", "ggplot2", "arrow", "mice", "Boruta", "mgcv", "furrr", "future")
original <- c(R = "4.6.0", glmnet = "5.0", metafor = "5.0-1", arrow = "25.0.1", ggplot2 = "4.0.3", mgcv = "1.9-4", lme4 = "2.0-6")
v <- data.frame(software = c("R", pk), main_analysis = NA_character_,
                additional_analyses = c(paste(R.version$major, R.version$minor, sep = "."), vapply(pk, function(p) as.character(utils::packageDescription(p)$Version), "")))
v$main_analysis <- unname(original[v$software]); v$main_analysis[is.na(v$main_analysis)] <- "not recorded"
v$main_analysis[v$software %in% c("mice", "furrr", "future")] <- "not used"
write.csv(v, "output/revisao/T11_package_versions.csv", row.names = FALSE)
sy <- function(k) tryCatch(system2("sysctl", c("-n", k), stdout = TRUE), error = function(e) NA, warning = function(w) NA)
hw <- data.frame(item = c("operating system", "CPU", "logical cores", "RAM (GB)"),
                 value = c(utils::sessionInfo()$running, sy("machdep.cpu.brand_string")[1], parallel::detectCores(), round(as.numeric(sy("hw.memsize")[1]) / 1024^3)))
write.csv(hw, "output/revisao/T11_hardware.csv", row.names = FALSE)
suppressMessages(invisible(lapply(pk, requireNamespace, quietly = TRUE)))
writeLines(capture.output(utils::sessionInfo()), "output/revisao/sessionInfo.txt")
print(v); print(hw)
