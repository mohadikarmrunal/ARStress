
# prepare workspace
setwd(file.path(dirname(rstudioapi::getActiveDocumentContext()$path)))
rm(list = ls())

source("functions.R")

# load data 
load(file="study.1.RData")


createTable(
    list(
      study.1.df$gender,
      study.1.df$native,
      study.1.df$experience.with.technical.equipment
    ),
    c("Gender", "Native", "Experience with technical equipment"),
    
    list(
      study.1.df$current.employment,
      study.1.df$current.professional.position
    ),
    c("Current employment", "Current position")
  )


print.tex.numeric.summary(study.1.df) %>% cat

