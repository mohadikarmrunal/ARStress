source(file.path(dirname(rstudioapi::getActiveDocumentContext()$path), "init.R"))


###############################
#
#   Load data files
#
###############################

load(file = "./02 RData/analysis.RData")

# Collect important t-test p-values
pvals.study1 <- list()
pvals.study2 <- list()
pvals.study3 <- list()
pvals.study4 <- list()

############################
#
# Hypotheses tests - Study 1 
# We do two sided t-tests to check if there is in general differences in means of two groups. We do not check here is one mean is less/greater than the other.)
# We have already arranged the dataframe as per participant ID: so, no need for arrange(participant.id)
# 
############################

############################
#
# H1: The adoption of digital resources is associated with a smaller subjective stress response relative to the adoption of paper-based resources. 
#
############################
#perceived for complex (supported)
pvals.study1$h1.complex.perceived <- t.test(
  study1.final.df %>% 
    subset(condition == "Digital" & resource == "adoption") %>%
  pull(stress.delta.complex),
  study1.final.df %>% 
    subset(condition == "Traditional" & resource == "adoption") %>%
    pull(stress.delta.complex)
)$p.value #%>%
#print.t.test


############################
#
# H2: The discontinuance of digital resources is associated with a larger subjective stress response relative to the discontinuance of paper-based resources. 
#
############################
#perceived for complex (supported)
pvals.study1$h2.complex.perceived <- t.test(
  study1.final.df %>% 
    subset(condition == "Digital" & resource == "discontinuance") %>%
    pull(stress.delta.complex),
  study1.final.df %>% 
    subset(condition == "Traditional" & resource == "discontinuance") %>%
    pull(stress.delta.complex)
)$p.value #%>%
#print.t.test


#Additional test for new H3 (supported)
t.test(
  study1.final.df %>% 
    subset(condition == "Digital" & resource == "discontinuance") %>%
    pull(stress.delta.complex) -
    study1.final.df %>% 
    subset(condition == "Digital" & resource == "adoption") %>%
    pull(stress.delta.complex),
  study1.final.df %>% 
    subset(condition == "Traditional" & resource == "discontinuance") %>%
    pull(stress.delta.complex) - 
    study1.final.df %>% 
    subset(condition == "Traditional" & resource == "adoption") %>%
    pull(stress.delta.complex) 
)

############################
#
# Hypotheses tests - Study 2 
# We do two sided t-tests to check if there is in general differences in means of two groups. We do not check here is one mean is less/greater than the other.)
# We have already arranged the dataframe as per participant ID: so, no need for arrange(participant.id)
# 
############################

# Probit Model to check if there is a pattern in the missing values
probit.study2 <- glm(
  missing ~ gender + age.range + bmi.category + learning.disorders + en.native + experience.gpt + experience.nreal, 
  data = study2.final.df,
  family = binomial(link = "probit")
)

#summary(probit.study2) 

############################
#
# H3a: The gain of digital resources reduces stress.
#
############################
#cortisol (supported)
pvals.study2$h1a.cortisol <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "lack")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value #%>%
  #print.t.test

pvals.study2$h1a.cortisol.w <- wilcox.test(
  study2.final.df %>%
    subset(resource == "lack") %>%
    subset(condition == "Digital") %>%
    pull(AUCi.cortisol),
  study2.final.df %>%
    subset(resource == "gain") %>%
    subset(condition == "Digital") %>%
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value


#perceived (supported)
pvals.study2$h1a.perceived <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "lack")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value # %>%
  #print.t.test

pvals.study2$h1a.perceived.w <- wilcox.test(
  study2.final.df %>% 
    subset(resource == "lack")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study2.final.df %>% 
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value # %>%

############################
#
# H3b: the loss of digital resources increases stress.
#
############################
#Cortisol (supported)
pvals.study2$h1b.cortisol <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value #%>%
  #print.t.test

pvals.study2$h1b.cortisol.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value

#Perceived (not supported)
pvals.study2$h1b.perceived <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value #%>%
  #print.t.test

pvals.study2$h1b.perceived.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value

############################
#
# H3c: The decrease in stress due to the gain of digital resources is smaller than the increase in stress due to the loss of digital resources. 
#
############################
#cortisol (supported)
pvals.study2$h1c.cortisol <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
    study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)
  ,
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # Since gain is already -ve, that is why loss-(-gain)
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
    study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value #%>%
  #print.t.test

pvals.study2$h1c.cortisol.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
    study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)
  ,
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # Since gain is already -ve, that is why loss-(-gain)
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
    study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value

#perceived (supported)
pvals.study2$h1c.perceived <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
  ,
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value #%>%
  #print.t.test

pvals.study2$h1c.perceived.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
    study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
  ,
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
    study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value 

############################
#
# H4a: The gain of traditional resources increases stress. 
#
############################
#cortisol (supported)
pvals.study2$h2a.cortisol <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "lack")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value #%>%
  #print.t.test

pvals.study2$h2a.cortisol.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "lack")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value 

#perceived (supported)
pvals.study2$h2a.perceived <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "lack")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value #%>%
  #print.t.test

pvals.study2$h2a.perceived.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "lack")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value

############################
#
# H4b: The loss of traditional resources increases stress. 
#
############################
#Cortisol (supported)
pvals.study2$h2b.cortisol <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value #%>%
  #print.t.test

pvals.study2$h2b.cortisol.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value

#perceived (not supported)
pvals.study2$h2b.perceived <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value #%>%
  #print.t.test

pvals.study2$h2b.perceived.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value

############################
#
# H4c: The increase in stress due to the gain of traditional resources is smaller than the increase in stress due to the loss of traditional resources. 
#
############################
#cortisol (marginally supported)
pvals.study2$h2c.cortisol <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)
  ,
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # Since gain is already -ve, that is why loss-(-gain)
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value #%>%
  #print.t.test

pvals.study2$h2c.cortisol.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
    study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)
  ,
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # Since gain is already -ve, that is why loss-(-gain)
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
    study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value

#perceived (supported)
pvals.study2$h2c.perceived <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
  ,
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived) -
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value #%>%
  #print.t.test

pvals.study2$h2c.perceived.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
    study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
  ,
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived) -
    study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value

############################
#
# H5: The stress reduction associated with the gain of digital resources is smaller than the stress increase associated with the gain of traditional resources.
#
############################

# Probit Model to check if there is a pattern in the missing values
probit.study3 <- glm(
  missing ~ gender + age.range + bmi.category + en.native + w.corr.lenses + experience.hololens + medications.pills, 
  data = study3.final.df,
  family = binomial(link = "probit")
)

#summary(probit.study3) 

#cortisol (not supported)
pvals.study2$h3.cortisol <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)
  ,
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "lack")      %>%  # Since gain is already -ve, that is why loss-(-gain)
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)
)$p.value #%>%                          # we do not need paired t-test here
  #print.t.test

pvals.study2$h3.cortisol.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
    study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)
  ,
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "lack")      %>%  # Since gain is already -ve, that is why loss-(-gain)
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
    study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)
)$p.value

#perceived (not supported)
pvals.study2$h3.perceived <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
  ,
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "lack")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived) -
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
)$p.value #%>%
  #print.t.test

pvals.study2$h3.perceived.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "lack")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
    study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
  ,
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "lack")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived) -
    study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
)$p.value

############################
#
# H6: The stress increase associated with the loss of digital resources is larger than the stress increase associated with the loss of traditional resources. 
# 
############################
#cortisol (not supported)
pvals.study2$h4.cortisol <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    arrange(participant.id) %>%           # ensure matching order
    pull(AUCi.cortisol)-
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    arrange(participant.id) %>%           # ensure matching order
    pull(AUCi.cortisol)
  ,
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # Since gain is already -ve, that is why loss-(-gain)
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
)$p.value #%>%
  #print.t.test

pvals.study2$h4.cortisol.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    arrange(participant.id) %>%           # ensure matching order
    pull(AUCi.cortisol)-
    study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    arrange(participant.id) %>%           # ensure matching order
    pull(AUCi.cortisol)
  ,
  study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "loss")      %>%  # Since gain is already -ve, that is why loss-(-gain)
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
    study2.final.df %>% 
    #filter(participant.id != 801) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
)$p.value 

#perceived (not supported)
pvals.study2$h4.perceived <- t.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
  ,
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived) -
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
)$p.value #%>%
  #print.t.test

pvals.study2$h4.perceived.w <- wilcox.test(
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
    study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
  ,
  study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "loss")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived) -
    study2.final.df %>% 
    #filter(participant.id != 103) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
)$p.value

############################
#
# Hypotheses tests - Study 3
#
############################

############################
#
# H1: The adoption of digital resources is associated with a smaller subjective stress response relative to the adoption of paper-based resources. 
#
############################
#Cortisol (not supported)
pvals.study3$h1.cortisol <- t.test(
  study3.final.df %>% 
    subset(condition == "Digital" & resource == "gain") %>%
    pull(AUCi.cortisol),
  study3.final.df %>% 
    subset(condition == "Traditional" & resource == "gain") %>%
    pull(AUCi.cortisol)
)$p.value #%>%
#print.t.test

pvals.study3$h1.cortisol.w <- wilcox.test(
  study3.final.df %>% 
    subset(condition == "Digital" & resource == "gain") %>%
    pull(AUCi.cortisol),
  study3.final.df %>% 
    subset(condition == "Traditional" & resource == "gain") %>%
    pull(AUCi.cortisol)
)$p.value #%>%
#print.t.test

#Perceived (supported)
pvals.study3$h1.perceived <- t.test(
  study3.final.df %>% 
    subset(condition == "Digital" & resource == "gain") %>%
    pull(AUCi.perceived),
  study3.final.df %>% 
    subset(condition == "Traditional" & resource == "gain") %>%
    pull(AUCi.perceived)
)$p.value #%>%
#print.t.test

pvals.study3$h1.perceived.w <- wilcox.test(
  study3.final.df %>% 
    subset(condition == "Digital" & resource == "gain") %>%
    pull(AUCi.perceived),
  study3.final.df %>% 
    subset(condition == "Traditional" & resource == "gain") %>%
    pull(AUCi.perceived)
)$p.value #%>%
#print.t.test

############################
#
# H2: The discontinuance of digital resources is associated with a larger subjective stress response relative to the discontinuance of paper-based resources. 
#
############################
#Cortisol (not supported)
pvals.study3$h2.cortisol <- t.test(
  study3.final.df %>% 
    subset(condition == "Digital" & resource == "loss") %>%
    pull(AUCi.cortisol),
  study3.final.df %>% 
    subset(condition == "Traditional" & resource == "loss") %>%
    pull(AUCi.cortisol)
)$p.value #%>%
#print.t.test

pvals.study3$h2.cortisol.w <- wilcox.test(
  study3.final.df %>% 
    subset(condition == "Digital" & resource == "loss") %>%
    pull(AUCi.cortisol),
  study3.final.df %>% 
    subset(condition == "Traditional" & resource == "loss") %>%
    pull(AUCi.cortisol)
)$p.value #%>%
#print.t.test

#Perceived (not supported)
pvals.study3$h2.perceived <- t.test(
  study3.final.df %>% 
    subset(condition == "Digital" & resource == "loss") %>%
    pull(AUCi.perceived),
  study3.final.df %>% 
    subset(condition == "Traditional" & resource == "loss") %>%
    pull(AUCi.perceived)
)$p.value #%>%
#print.t.test

pvals.study3$h2.perceived.w <- wilcox.test(
  study3.final.df %>% 
    subset(condition == "Digital" & resource == "loss") %>%
    pull(AUCi.perceived),
  study3.final.df %>% 
    subset(condition == "Traditional" & resource == "loss") %>%
    pull(AUCi.perceived)
)$p.value #%>%
#print.t.test

############################
#
# H3b: the loss of digital resources increases stress.
#
############################
#Cortisol (supported)
pvals.study3$h1b.cortisol <- t.test(
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value #%>%
#print.t.test

pvals.study3$h1b.cortisol.w <- wilcox.test(
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value

#Perceived (supported)
pvals.study3$h1b.perceived <- t.test(
  study3.final.df %>% 
    #filter(participant.id != 341) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study3.final.df %>% 
    #filter(participant.id != 341) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value #%>%
#print.t.test

pvals.study3$h1b.perceived.w <- wilcox.test(
  study3.final.df %>% 
    #filter(participant.id != 341) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study3.final.df %>% 
    #filter(participant.id != 341) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value

############################
#
# H4b: The loss of traditional resources increases stress. 
#
############################
#Cortisol (not supported)
pvals.study3$h2b.cortisol <- t.test(
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value #%>%
#print.t.test

pvals.study3$h2b.cortisol.w <- wilcox.test(
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value

#perceived (supported)
pvals.study3$h2b.perceived <- t.test(
  study3.final.df %>% 
    #filter(participant.id != 341) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study3.final.df %>% 
    #filter(participant.id != 341) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value #%>%
#print.t.test

pvals.study3$h2b.perceived.w <- wilcox.test(
  study3.final.df %>% 
    #filter(participant.id != 341) %>%
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  study3.final.df %>% 
    #filter(participant.id != 341) %>%
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
  paired = TRUE
)$p.value

############################
#
# H4: The stress increase associated with the loss of digital resources is larger than the stress increase associated with the loss of traditional resources. 
# 
############################
#cortisol (not supported)
pvals.study3$h4.cortisol <- t.test(
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "loss")      %>%  # Since gain and loss are already -ve, that is why loss-(-gain)
    subset(condition == "Digital")     %>%  # condition in hypothesis
    arrange(participant.id) %>%           # ensure matching order
    pull(AUCi.cortisol)-
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    arrange(participant.id) %>%           # ensure matching order
    pull(AUCi.cortisol)
  ,
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "loss")      %>% 
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
)$p.value #%>%
#print.t.test

pvals.study3$h4.cortisol.w <- wilcox.test(
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "loss")      %>%  # Since gain and loss are already -ve, that is why loss-(-gain)
    subset(condition == "Digital")     %>%  # condition in hypothesis
    arrange(participant.id) %>%           # ensure matching order
    pull(AUCi.cortisol)-
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    arrange(participant.id) %>%           # ensure matching order
    pull(AUCi.cortisol)
  ,
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "loss")      %>% 
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)-
  study3.final.df %>% 
    #filter(!participant.id %in% c(394, 451)) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol),
)$p.value

#perceived (supported)
pvals.study3$h4.perceived <- t.test(
  study3.final.df %>% 
    filter(participant.id != 341) %>%
    subset(resource == "loss")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
  study3.final.df %>% 
    filter(participant.id != 341) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
  ,
  study3.final.df %>% 
    filter(participant.id != 341) %>%
    subset(resource == "loss")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
  study3.final.df %>% 
    filter(participant.id != 341) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
)$p.value #%>%
#print.t.test

pvals.study3$h4.perceived.w <- wilcox.test(
  study3.final.df %>% 
    filter(participant.id != 341) %>%
    subset(resource == "loss")      %>%  # 
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
  study3.final.df %>% 
    filter(participant.id != 341) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
  ,
  study3.final.df %>% 
    filter(participant.id != 341) %>%
    subset(resource == "loss")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived)-
  study3.final.df %>% 
    filter(participant.id != 341) %>%
    subset(resource == "gain")      %>%  #
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived),
)$p.value

############################
#
# Hypotheses tests - Study 4
#
############################


############################
#
# Stress change from digital to traditional
#
############################
#Cortisol (supported)
pvals.study4$cortisol <- t.test(
  study4.final.df %>% 
    subset(resource == "traditional")      %>%  # this is the task for hypothesis testing
    pull(AUCi.cortisol),
  study4.final.df %>% 
    subset(resource == "digital")      %>%  # this is the task for hypothesis testing
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value #%>%
#print.t.test

pvals.study4$cortisol.w <- wilcox.test(
  study4.final.df %>% 
    subset(resource == "traditional")      %>%  # this is the task for hypothesis testing
    pull(AUCi.cortisol),
  study4.final.df %>% 
    subset(resource == "digital")      %>%  # this is the task for hypothesis testing
    pull(AUCi.cortisol),
  paired = TRUE
)$p.value

#Perceived (supported)
pvals.study4$perceived <- t.test(
  study4.final.df %>% 
    subset(resource == "traditional")      %>%  # this is the task for hypothesis testing
    pull(AUCi.perceived),
  study4.final.df %>% 
    subset(resource == "digital")      %>%  # this is the task for hypothesis testing
    pull(AUCi.perceived),
  paired = TRUE
)$p.value #%>%
#print.t.test

pvals.study4$perceived.w <- wilcox.test(
  study4.final.df %>% 
    subset(resource == "traditional")      %>%  # this is the task for hypothesis testing
    pull(AUCi.perceived),
  study4.final.df %>% 
    subset(resource == "digital")      %>%  # this is the task for hypothesis testing
    pull(AUCi.perceived),
  paired = TRUE
)$p.value

############################
#
# Comparing stress when you move to traditional (from study 4) vs loss after digital (from study 3) 
#
############################
#Cortisol (not supported)
pvals.study4$traditionalvslossdigital.cortisol <- t.test(
  study4.final.df %>% 
    subset(resource == "traditional")      %>%  # this is the task for hypothesis testing
    pull(AUCi.cortisol),
  study3.final.df %>% 
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)
)$p.value #%>%
#print.t.test

#perceived (not supported)
pvals.study4$traditionalvslossdigital.perceived <- t.test(
  study4.final.df %>% 
    subset(resource == "traditional")      %>%  # this is the task for hypothesis testing
    pull(AUCi.perceived),
  study3.final.df %>% 
    subset(resource == "loss")      %>%  # this is the task for hypothesis testing
    subset(condition == "Digital")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
)$p.value #%>%
#print.t.test

############################
#
# Comparing stress when you move to traditional (from study 4) vs gain traditional at first place (from study 3) 
#
############################
#Cortisol (not supported)
pvals.study4$traditionalvsgaintraditional.cortisol <- t.test(
  study4.final.df %>% 
    subset(resource == "traditional")      %>%  # this is the task for hypothesis testing
    pull(AUCi.cortisol),
  study3.final.df %>% 
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.cortisol)
)$p.value #%>%
#print.t.test

#perceived (not supported)
pvals.study4$traditionalvsgaintraditional.perceived <- t.test(
  study4.final.df %>% 
    subset(resource == "traditional")      %>%  # this is the task for hypothesis testing
    pull(AUCi.perceived),
  study3.final.df %>% 
    subset(resource == "gain")      %>%  # this is the task for hypothesis testing
    subset(condition == "Traditional")     %>%  # condition in hypothesis
    pull(AUCi.perceived)
)$p.value #%>%
#print.t.test

# Save the p-values to a file
save(pvals.study1, pvals.study2, pvals.study3, pvals.study4, file = "./02 RData/pvals.RData")
