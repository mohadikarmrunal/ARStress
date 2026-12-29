source(file.path(dirname(rstudioapi::getActiveDocumentContext()$path), "init.R"))


###############################
#
#   Load raw files
#
###############################

load(file = "./02 RData/analysis.RData")


###############################
#
#
#   STUDY 1
#
#
###############################


# let's take a quick look what we have
Hmisc::describe(study1.final.df)

###############################
#
#
#   STUDY 2
#
#
###############################

# let's take a quick look what we have
Hmisc::describe(study2.final.df)

###### 
# 
# Factor variables - Table 1
#

study2.subject.df <- dplyr::filter(study2.final.df, resource == "lack")

study2.subject.df <- study2.subject.df %>%
  dplyr::mutate(
    gender = factor(gender, levels = c(0, 1, 2),
                    labels = c("male", "female", "diverse")),
    en.native = factor(en.native, levels = c(1, 0),
                       labels = c("yes", "no")),
    learning.disorders = factor(learning.disorders, levels = c(1, 0),
                                labels = c("yes", "no")),
    # Optional: keep your BMI order
    bmi.category = factor(bmi.category,
                          levels = c("underweight","normal.weight","overweight",
                                     "obesity.class.i","obesity.class.ii","obesity.class.iii"))
  )

print.table.1<-function(df){
  output <- createTable(list(df$gender,
                             df$learning.disorders,
                             df$experience.nreal
  ),
  c("gender","learning disorder","experience with AR"),
  list(df$en.native,
       df$bmi.category,
       df$experience.gpt),
  c("native english speaker","BMI category","experience with GPT"))
  clipr::write_clip(output)
}

print.table.1(study2.subject.df)  # <- not study2.final.df


#Randomization check
subject2.df %>%
       count(bmi, condition) %>%
       tidyr::pivot_wider(names_from = condition, values_from = n, values_fill = 0) %>%
       select(-bmi) %>%
       as.matrix() %>%
       chisq.test()

# List the demographic columns that should be factors
factor_vars <- c(
  "gender",
  "learning.disorders",
  "experience.nreal",
  "en.native",
  "bmi.category",
  "experience.gpt"
)

# Convert them all to factor
study2.final.df[factor_vars] <- lapply(study2.final.df[factor_vars], factor)

# -------------- run it --------------
run.chisq.tests(study2.final.df)



###### 
# 
# Cont. variables - Table 2
#

#Panel A
cat(print.sample.description(study2.subject.df$age, "age (years)"))
cat(print.sample.description(study2.subject.df$bmi, "BMI"))

#Panel B
cat(print.sample.description(study2.final.df$AUCi.cortisol[study2.final.df$resource == "lack"], "$\\text{AUCi}_{\\text{cortisol}}$ (absence)"))
cat(print.sample.description(study2.final.df$AUCi.cortisol[study2.final.df$resource == "gain"], "$\\text{AUCi}_{\\text{cortisol}}$ (adoption)"))
cat(print.sample.description(study2.final.df$AUCi.cortisol[study2.final.df$resource == "loss"], "$\\text{AUCi}_{\\text{cortisol}}$ (discontinuance)"))
cat(print.sample.description(study2.final.df$AUCi.cortisol[study2.final.df$resource == "lack"]-study2.final.df$AUCi.cortisol[study2.final.df$resource == "gain"], "$\\text{AUCi}_{\\text{cortisol}}$ (absence to adoption)"))
cat(print.sample.description(study2.final.df$AUCi.cortisol[study2.final.df$resource == "loss"]-study2.final.df$AUCi.cortisol[study2.final.df$resource == "gain"], "$\\text{AUCi}_{\\text{cortisol}}$ (adoption to discontinuance)"))
cat(print.sample.description(study2.final.df$AUCi.perceived[study2.final.df$resource == "lack"], "$\\text{AUCi}_{\\text{perceived}}$ (lack)"))
cat(print.sample.description(study2.final.df$AUCi.perceived[study2.final.df$resource == "gain"], "$\\text{AUCi}_{\\text{perceived}}$ (adoption)"))
cat(print.sample.description(study2.final.df$AUCi.perceived[study2.final.df$resource == "loss"], "$\\text{AUCi}_{\\text{perceived}}$ (discontinuance)"))
cat(print.sample.description(study2.final.df$AUCi.perceived[study2.final.df$resource == "lack"]-study2.final.df$AUCi.perceived[study2.final.df$resource == "gain"], "$\\text{AUCi}_{\\text{perceived}}$ (absence to adoption)"))
cat(print.sample.description(study2.final.df$AUCi.perceived[study2.final.df$resource == "loss"]-study2.final.df$AUCi.perceived[study2.final.df$resource == "gain"], "$\\text{AUCi}_{\\text{perceived}}$ (adoption to discontinuance)"))

###############################
#
#
#   STUDY 3
#
#
###############################


# let's take a quick look what we have
Hmisc::describe(study3.final.df)


###### 
# 
# Factor variables - Table 1
#

study3.subject.df <- dplyr::filter(study3.final.df, resource == "baseline")

study3.subject.df <- study3.subject.df %>%
  dplyr::mutate(
    gender = factor(gender, levels = c(0, 1, 2),
                    labels = c("male", "female", "diverse")),
    en.native = factor(en.native, levels = c(1, 0),
                       labels = c("yes", "no")),
    w.corr.lenses = factor(w.corr.lenses, levels = c(1, 0),
                       labels = c("yes", "no")),
    bmi.category = factor(bmi.category,
                          levels = c("underweight","normal.weight","overweight",
                                     "obesity.class.i","obesity.class.ii","obesity.class.iii"))
  )

print.table.study.3<-function(df){
  output <- createTable(list(df$gender,
                             df$w.corr.lenses,
                             df$experience.hololens
  ),
  c("gender","wearing glasses/contacts","experience with AR"),
  list(df$en.native,
       df$bmi.category),
  c("native english speaker","BMI category"))
  clipr::write_clip(output)
}

print.table.study.3(study3.subject.df)  # <- not study2.final.df

#Randomization Check
study3.final.df$batch <- factor(study3.final.df$condition)

# List the demographic columns that should be factors
factor_vars <- c(
  "gender",
  "w.corr.lenses",
  "experience.hololens",
  "en.native",
  "bmi.category"
)

# Convert them all to factor
study3.final.df[factor_vars] <- lapply(study3.final.df[factor_vars], factor)

# -------------- run it --------------
run.chisq.tests(study3.final.df)

###### 
# 
# Cont. variables - Table 2
#

#Panel A
cat(print.sample.description(study3.subject.df$age, "age (years)"))
cat(print.sample.description(study3.subject.df$bmi, "BMI"))

#Panel B
cat(print.sample.description(study3.final.df$AUCi.cortisol[study3.final.df$resource == "baseline"], "$\\text{AUCi}_{\\text{cortisol}}$ (baseline)"))
cat(print.sample.description(study3.final.df$AUCi.cortisol[study3.final.df$resource == "gain"], "$\\text{AUCi}_{\\text{cortisol}}$ (adoption)"))
cat(print.sample.description(study3.final.df$AUCi.cortisol[study3.final.df$resource == "loss"], "$\\text{AUCi}_{\\text{cortisol}}$ (discontinuance)"))
cat(print.sample.description(study3.final.df$AUCi.perceived[study3.final.df$resource == "baseline"], "$\\text{AUCi}_{\\text{perceived}}$ (baseline)"))
cat(print.sample.description(study3.final.df$AUCi.perceived[study3.final.df$resource == "gain"], "$\\text{AUCi}_{\\text{perceived}}$ (adoption)"))
cat(print.sample.description(study3.final.df$AUCi.perceived[study3.final.df$resource == "loss"], "$\\text{AUCi}_{\\text{perceived}}$ (discontinuance)"))


###############################
#
#
#   STUDY 4
#
#
###############################


# let's take a quick look what we have
Hmisc::describe(study4.final.df)


###### 
# 
# Factor variables - Table 1
#

study4.subject.df <- dplyr::filter(study4.final.df, resource == "baseline")

study4.subject.df <- study4.subject.df %>%
  dplyr::mutate(
    gender = factor(gender, levels = c(0, 1, 2),
                    labels = c("male", "female", "diverse")),
    en.native = factor(en.native, levels = c(1, 0),
                       labels = c("yes", "no")),
    w.corr.lenses = factor(w.corr.lenses, levels = c(1, 0),
                           labels = c("yes", "no")),
    bmi.category = factor(bmi.category,
                          levels = c("underweight","normal.weight","overweight",
                                     "obesity.class.i","obesity.class.ii","obesity.class.iii"))
  )

print.table.study.3<-function(df){
  output <- createTable(list(df$gender,
                             df$w.corr.lenses,
                             df$experience.hololens
  ),
  c("gender","wearing glasses/contacts","experience with AR"),
  list(df$en.native,
       df$bmi.category),
  c("native english speaker","BMI category"))
  clipr::write_clip(output)
}

print.table.study.3(study4.subject.df)  # <- not study2.final.df



###### 
# 
# Cont. variables - Table 2
#

#Panel A
cat(print.sample.description(study4.subject.df$age, "age (years)"))
cat(print.sample.description(study4.subject.df$bmi, "BMI"))

#Panel B
cat(print.sample.description(study4.final.df$AUCi.cortisol[study4.final.df$resource == "baseline"], "$\\text{AUCi}_{\\text{cortisol}}$ (baseline)"))
cat(print.sample.description(study4.final.df$AUCi.cortisol[study4.final.df$resource == "digital"], "$\\text{AUCi}_{\\text{cortisol}}$ (digital)"))
cat(print.sample.description(study4.final.df$AUCi.cortisol[study4.final.df$resource == "traditional"], "$\\text{AUCi}_{\\text{cortisol}}$ (traditional)"))


cat(print.sample.description(study4.final.df$AUCi.perceived[study4.final.df$resource == "baseline"], "$\\text{AUCi}_{\\text{perceived}}$ (baseline)"))
cat(print.sample.description(study4.final.df$AUCi.perceived[study4.final.df$resource == "digital"], "$\\text{AUCi}_{\\text{perceived}}$ (digital)"))
cat(print.sample.description(study4.final.df$AUCi.perceived[study4.final.df$resource == "traditional"], "$\\text{AUCi}_{\\text{perceived}}$ (traditional)"))




# functions
se <- function(x) sd(x)/sqrt(length(x))


###### 
# 
# Correlation Table -- Table 3 (Panel A)
#
#######


corr.matrix.experiment <- subject.df %>%
  select(c(
          "AR",
          "random.dyad",
          "technician",
          "task.s.1",
          "task.s.2",
          "task.s.3",
          "task.c.1",
          "task.c.2",
          "task.c.3")) %>% 
  rename_with(~ gsub("AR", "AR (1=yes)", .)) %>%
  rename_with(~ gsub("random.dyad", "random dyad (1=yes)", .)) %>%
  rename_with(~ gsub("technician", "technician (1=yes)", .)) %>%
  rename_with(~ gsub("task.s.1", "repair time (simple task 1)", .))  %>%
  rename_with(~ gsub("task.s.2", "repair time (simple task 2)", .))  %>%
  rename_with(~ gsub("task.s.3", "repair time (simple task 3)", .))  %>%
  rename_with(~ gsub("task.c.1", "repair time (complex task 1)", .))  %>%
  rename_with(~ gsub("task.c.2", "repair time (complex task 2)", .))  %>%
  rename_with(~ gsub("task.c.3", "repair time (complex task 3)", .))  %>% 
  as.matrix %>%
  apply(., 2., as.numeric) %>%
  Hmisc::rcorr(., type = "pearson")

corr.matrix.experiment %>% print.corr.matrix

######################### 
# 
# Correlation Table -- Table 3 (Panel B)
#
#########################

corr.matrix.survey <- subject.df %>%
  select(c(
          "AR",
          "random.dyad",
          "technician",
          "same.preference",
          "varying.preference",
          "same.important.for.complex",
          "varying.important.for.complex",
          "fast.repair.onsite",
          "team.relationships",
          "problem.solving",
          "skills.and.learning")) %>% 
  rename_with(~ gsub("AR", "AR (1=yes)", .)) %>%
  rename_with(~ gsub("random.dyad", "random dyad (1=yes)", .)) %>%
  rename_with(~ gsub("technician", "technician (1=yes)", .)) %>%
  rename_with(~ gsub("same.preference", "preference for fixed dyad", .)) %>%
  rename_with(~ gsub("varying.preference", "preference for random dyad", .)) %>%
  rename_with(~ gsub("same.important.for.complex", "importance of fixed dyad for complex task", .)) %>%
  rename_with(~ gsub("varying.important.for.complex", "importance of random dyad for complex task", .)) %>%
  rename_with(~ gsub("fast.repair.onsite", "benefits of onsite collaboration", .)) %>%
  rename_with(~ gsub("team.relationships", "team relationship quality", .)) %>%
  rename_with(~ gsub("problem.solving", "team ability to solve problem", .))  %>%
  rename_with(~ gsub("skills.and.learning", "team ability to acquire skills and learn", .))  %>% 
  as.matrix %>%
  apply(., 2., as.numeric) %>%
  Hmisc::rcorr(., type = "pearson")



corr.matrix.survey %>% print.corr.matrix

######################### 
# 
# Mean Table -- Table 4
#
#########################

print.latex.mean.row(
  task.df %>% subset(task == 3 & task.type == "s" & AR == FALSE),
  proximity.label = "ONSITE",
  complexity.label = "simple"
)

print.latex.mean.row(
  task.df %>% subset(task == 3 & task.type == "c" & AR == FALSE),
  proximity.label = "ONSITE",
  complexity.label = "complex"
)

print.latex.mean.row(
  task.df %>% subset(task == 3 & task.type == "s" & AR == TRUE),
  proximity.label = "AR",
  complexity.label = "simple"
)

print.latex.mean.row(
  task.df %>% subset(task == 3 & task.type == "c" & AR == TRUE),
  proximity.label = "AR",
  complexity.label = "complex"
)


############################
#
# Randomization checks
#
############################

# todo: make group-wise comparisons with chi^2 tests and t.tests

# Function to perform chi-square tests. Chi square test more applicable as the data is non numeric.
run.chisq.test <- function(var1, var2, var1.label, var2.label) {
  test.result <- chisq.test(table(var1, var2))
  data.frame(
    Variable.1 = var1.label,
    Variable.2 = var2.label,
    Chi.Square = round(test.result$statistic, 2),
    df = test.result$parameter,
    p_value = format.pval(test.result$p.value, digits = 3, eps = 0.001)
  )
}

# Run all chi-square tests and store results
randomization.results <- bind_rows(
  run.chisq.test(subject.df$AR, subject.df$edu.factor, "AR", "education"),
  run.chisq.test(subject.df$random.dyad, subject.df$edu.factor, "Random Dyad", "education"),
  run.chisq.test(subject.df$AR, subject.df$major.factor, "AR", "major"),
  run.chisq.test(subject.df$random.dyad, subject.df$major.factor, "Random Dyad", "major"),
  run.chisq.test(subject.df$AR, subject.df$gender.factor, "AR", "gender"),
  run.chisq.test(subject.df$random.dyad, subject.df$gender.factor, "Random Dyad", "gender"),
  run.chisq.test(subject.df$AR, subject.df$years.of.work.ex.factor, "AR", "year of work experience"),
  run.chisq.test(subject.df$random.dyad, subject.df$years.of.work.ex.factor, "Random Dyad", "year of work experience"),
  run.chisq.test(subject.df$AR, subject.df$ar.experience.factor, "AR", "AR experience"),
  run.chisq.test(subject.df$random.dyad, subject.df$ar.experience.factor, "Random Dyad", "AR experience"),
  run.chisq.test(subject.df$AR, subject.df$electricals.experience.factor, "AR", "electrical equipment experience"),
  run.chisq.test(subject.df$random.dyad, subject.df$electricals.experience.factor, "Random Dyad", "electrical equipment experience"),
  run.chisq.test(subject.df$AR, subject.df$open.to.new.technologies.factor, "AR", "open to new technology"),
  run.chisq.test(subject.df$random.dyad, subject.df$open.to.new.technologies.factor, "Random Dyad", "open to new technology")
)



#chisq_NoAR_gender <- subject.df %>%
#  filter(AR == FALSE) %>%  # Filter for AR = FALSE
#  with(chisq.test(table(random.dyad, gender.factor), simulate.p.value = TRUE)) %>% 
#  print # Run Chi-square test

#chisq_AR_gender <- subject.df %>%
#  filter(AR == TRUE) %>%
#  mutate(gender.factor = droplevels(gender.factor)) %>%  # Remove empty levels
#  with(chisq.test(table(random.dyad, gender.factor), simulate.p.value = TRUE))

# Chi-square test for electricals experience distribution by dyad type
#chisq_NoAR_electricexp <- subject.df %>%
#  filter(AR == FALSE) %>%  # Filter for AR = FALSE
#  mutate(electricals.experience.factor = droplevels(electricals.experience.factor)) %>%  # Remove empty levels
#  with(chisq.test(table(random.dyad, electricals.experience.factor), simulate.p.value = TRUE))  # Run Chi-square test

#chisq_AR_electricexp <- subject.df %>%
#  filter(AR == TRUE) %>%
#  mutate(electricals.experience.factor = droplevels(electricals.experience.factor)) %>%  # Remove empty levels
#  with(chisq.test(table(random.dyad, electricals.experience.factor), simulate.p.value = TRUE))

# Chi-square test for AR experience distribution by dyad type
#chisq_AR_ARexp <- subject.df %>%
#  filter(AR == TRUE) %>%
#  mutate(ar.experience.factor = droplevels(ar.experience.factor)) %>%  # Remove empty levels
#  with(chisq.test(table(random.dyad, ar.experience.factor), simulate.p.value = TRUE))

# Chi-square test for open.to.new.technologies distribution by dyad type
#chisq_NoAR_techopen <- subject.df %>%
#  filter(AR == FALSE) %>%  # Filter for AR = FALSE
#  mutate(open.to.new.technologies.factor = droplevels(open.to.new.technologies.factor)) %>%  # Remove empty levels
#  with(chisq.test(table(random.dyad, open.to.new.technologies.factor), simulate.p.value = TRUE))  # Run Chi-square test

#chisq_AR_techopen <- subject.df %>%
#  filter(AR == TRUE) %>%
#  mutate(open.to.new.technologies.factor = droplevels(open.to.new.technologies.factor)) %>%  # Remove empty levels
#  with(chisq.test(table(random.dyad, open.to.new.technologies.factor), simulate.p.value = TRUE))
