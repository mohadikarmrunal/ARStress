
# prepare workspace
setwd(file.path(dirname(rstudioapi::getActiveDocumentContext()$path)))
rm(list = ls())

# load data 

load(file="study.1.RData")

# demographics
lapply(Filter(function(x) is.factor(x) || is.character(x), study.1.df), plyr::count)

# continuous variables
data.frame(t(sapply(Filter(is.numeric, study.1.df), \(x) c(n = sum(!is.na(x)), mean = mean(x, na.rm=TRUE), median = median(x, na.rm=TRUE), sd = sd(x, na.rm=TRUE), min = min(x, na.rm=TRUE), max = max(x, na.rm=TRUE)))))

study.1.df  %>% 
    group_by(treatment)  %>% 
    dplyr::summarize(mean.stress.adoption = mean(perceived.delta.stress.adoption),mean.stress.discontinuance = mean(perceived.delta.stress.discontinuance),
                     sd.stress.adoption = sd(perceived.delta.stress.adoption), sd.stress.discontinuance = sd(perceived.delta.stress.discontinuance)) %>% 
   tidyr::pivot_longer(
    cols = -treatment,
    names_to = c("stat", "phase"),
    names_pattern = "(mean|sd)\\.stress\\.(.*)",
    values_to = "value"
  ) %>%
  tidyr::pivot_wider(
    names_from = stat,
    values_from = value
  )
