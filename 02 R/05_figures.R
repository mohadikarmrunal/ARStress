source(file.path(dirname(rstudioapi::getActiveDocumentContext()$path), "init.R"))

###############################
#
#   Load raw files
#
###############################

load(file = "./02 RData/analysis.RData")
load(file = "./02 RData/pvals.RData")

##############################
#Function to calculate significance stars from p-value

# Function to convert p-value to stars
get.significance.stars <- function(p_value) {
  if (p_value <= 0.001) {
    return("***")
  } else if (p_value <= 0.01) {
    return("**")
  } else if (p_value <= 0.05) {
    return("*")
  } else if (p_value <= 0.10) {
    return("+")  
  } else {
    return("n.s.")
  }
}

# Function to summarize the study data
summarize.study.data <- function(df, measure) {
  df %>%
    group_by(condition.label, resource) %>%
    summarize(
      mean = mean(.data[[measure]], na.rm = TRUE),
      std.err = sd(.data[[measure]], na.rm = TRUE) / sqrt(n()),
      sd = sd(.data[[measure]], na.rm = TRUE),
      n = n(),
      .groups = "drop"
    )
}

# Function to add hypothesis annotations for mean plot (arrows, texts)
study2.add.mean.hypothesis.annotations <- function(df, sigstars, measure.label) {
  ymax <- max((df$mean+abs(df$sd)), na.rm = TRUE) * 1.1
  ytext <- max((df$mean+abs(df$sd)), na.rm = TRUE) * 1.15
  
  list(
    # DIGITAL H1a
    geom_segment(data = subset(df, condition.label == "digital"),
                 aes(x = 1, xend = 1.9, y = ymax, yend = ymax),
                 color = cbPalette[6], linewidth = 0.75),
    geom_segment(data = subset(df, condition.label == "digital"),
                 aes(x = 1, xend = 1, y = ymax, yend = mean[resource == "lack" & condition.label == "digital"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_segment(data = subset(df, condition.label == "digital"),
                 aes(x = 1.9, xend = 1.9, y = ymax, yend = mean[resource == "gain" & condition.label == "digital"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_text(data = subset(df, condition.label == "digital"),
              aes(x = 1.45, y = ytext, label = paste0("H3a ", sigstars[[paste0("h1a.", measure.label)]])),
              color = cbPalette[6], size = 5, family = "latex"),
    
    # DIGITAL H1b
    geom_segment(data = subset(df, condition.label == "digital"),
                 aes(x = 2.1, xend = 3, y = ymax, yend = ymax),
                 color = cbPalette[6], linewidth = 0.75),
    geom_segment(data = subset(df, condition.label == "digital"),
                 aes(x = 2.1, xend = 2.1, y = ymax, yend = mean[resource == "gain" & condition.label == "digital"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_segment(data = subset(df, condition.label == "digital"),
                 aes(x = 3, xend = 3, y = ymax, yend = mean[resource == "loss" & condition.label == "digital"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_text(data = subset(df, condition.label == "digital"),
              aes(x = 2.55, y = ytext, label = paste0("H3b ", sigstars[[paste0("h1b.", measure.label)]])),
              color = cbPalette[6], size = 5, family = "latex"),
    
    # TRADITIONAL H2a
    geom_segment(data = subset(df, condition.label == "paper-based"),
                 aes(x = 1, xend = 1.9, y = ymax, yend = ymax),
                 color = cbPalette[6], linewidth = 0.75),
    geom_segment(data = subset(df, condition.label == "paper-based"),
                 aes(x = 1, xend = 1, y = ymax, yend = mean[resource == "lack" & condition.label == "paper-based"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_segment(data = subset(df, condition.label == "paper-based"),
                 aes(x = 1.9, xend = 1.9, y = ymax, yend = mean[resource == "gain" & condition.label == "paper-based"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_text(data = subset(df, condition.label == "paper-based"),
              aes(x = 1.45, y = ytext, label = paste0("H4a ", sigstars[[paste0("h2a.", measure.label)]])),
              color = cbPalette[6], size = 5, family = "latex"),
    
    # TRADITIONAL H2b
    geom_segment(data = subset(df, condition.label == "paper-based"),
                 aes(x = 2.1, xend = 3, y = ymax, yend = ymax),
                 color = cbPalette[6], linewidth = 0.75),
    geom_segment(data = subset(df, condition.label == "paper-based"),
                 aes(x = 2.1, xend = 2.1, y = ymax, yend = mean[resource == "gain" & condition.label == "paper-based"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_segment(data = subset(df, condition.label == "paper-based"),
                 aes(x = 3, xend = 3, y = ymax, yend = mean[resource == "loss" & condition.label == "paper-based"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_text(data = subset(df, condition.label == "paper-based"),
              aes(x = 2.55, y = ytext, label = paste0("H4b ", sigstars[[paste0("h2b.", measure.label)]])),
              color = cbPalette[6], size = 5, family = "latex")
  )
}

study3.add.mean.hypothesis.annotations <- function(df, sigstars, measure.label) {
  ymax <- max((abs(df$mean)+abs(df$sd)), na.rm = TRUE) * 0.9
  ytext <- max((abs(df$mean)+abs(df$sd)), na.rm = TRUE) * 1
  
  layers <- list()
  
  # DIGITAL: gain vs loss
  layers <- append(layers, list(
    geom_segment(data = subset(df, condition.label == "digital"),
                 aes(x = 1, xend = 2, y = ymax, yend = ymax),
                 color = cbPalette[6], linewidth = 0.75),
    geom_segment(data = subset(df, condition.label == "digital"),
                 aes(x = 1, xend = 1, y = ymax, yend = mean[resource == "gain" & condition.label == "digital"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_segment(data = subset(df, condition.label == "digital"),
                 aes(x = 2, xend = 2, y = ymax, yend = mean[resource == "loss" & condition.label == "digital"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_text(data = subset(df, condition.label == "digital"),
              aes(x = 1.5, y = ytext, label = paste0("H1b ", sigstars[[paste0("h1b.", measure.label)]])),
              color = cbPalette[6], size = 5, family = "latex")
  ))
  
  # TRADITIONAL: gain vs loss
  layers <- append(layers, list(
    geom_segment(data = subset(df, condition.label == "paper-based"),
                 aes(x = 1, xend = 2, y = ymax, yend = ymax),
                 color = cbPalette[6], linewidth = 0.75),
    geom_segment(data = subset(df, condition.label == "paper-based"),
                 aes(x = 1, xend = 1, y = ymax, yend = mean[resource == "gain" & condition.label == "paper-based"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_segment(data = subset(df, condition.label == "paper-based"),
                 aes(x = 2, xend = 2, y = ymax, yend = mean[resource == "loss" & condition.label == "paper-based"]),
                 color = cbPalette[6], linewidth = 0.75, arrow = arrow_single),
    geom_text(data = subset(df, condition.label == "paper-based"),
              aes(x = 1.5, y = ytext, label = paste0("H2b ", sigstars[[paste0("h2b.", measure.label)]])),
              color = cbPalette[6], size = 5, family = "latex")
  ))
  
  return(layers)
}


# Function to create mean plot
create.mean.plot <- function(summary.df, sigstars, y.label, measure.label) {
  ggplot(summary.df, aes(x = resource.label, y = mean, fill = condition.label)) +
    geom_bar(stat = "identity", color = cbPalette[4], position = position_dodge(width = 0.9), alpha = 0.5) +
    scale_fill_manual(values = c("digital" = cbPalette[2], "paper-based" = cbPalette[2]), guide = "none") +
    geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                  width = 0.2, position = position_dodge(width = 0.9)) +
    labs(x = "", y = y.label) +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          strip.background = element_blank(),
          strip.placement = "outside",
          strip.text.x = element_text(size = 20, face = "bold"),
          axis.line = element_line(colour = "black"),
          plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
          text = element_text(size = 24, family = "latex")) +
    facet_grid(. ~ condition.label, switch = "x") 
}

create.mean.plot <- function(summary.df, sigstars, y.label, measure.label) {
  # Check which annotation logic to use
  is.study2 <- "lack" %in% summary.df$resource
  annotation.fn <- if (is.study2) study2.add.mean.hypothesis.annotations else study3.add.mean.hypothesis.annotations
  
  ggplot(summary.df, aes(x = resource.label, y = mean, fill = condition.label)) +
    geom_bar(stat = "identity", color = cbPalette[4], position = position_dodge(width = 0.9), alpha = 0.5) +
    scale_fill_manual(values = c("digital" = cbPalette[2], "paper-based" = cbPalette[2]), guide = "none") +
    geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                  width = 0.2, position = position_dodge(width = 0.9)) +
    labs(x = "", y = y.label) +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          strip.background = element_blank(),
          strip.placement = "outside",
          strip.text.x = element_text(size = 20, face = "bold"),
          axis.line = element_line(colour = "black"),
          plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
          text = element_text(size = 24, family = "latex")) +
    facet_grid(. ~ condition.label, switch = "x") +
    annotation.fn(summary.df, sigstars, measure.label)
}


################################
#
#
#   FIGURES
#
#
################################

# Define color and pattern palettes globally
cbPalette <- c( "#F9F9F6", "#D5D5D5","#BABABA", "#3B3B3B", "#636363", "#0072B2", "#005293", "#CC79A7")

# Define arrow globally
arrow_single <- arrow(length = unit(0.02, "npc"), type = "closed")
arrow_double <- arrow(length = unit(0.015, "npc"), type = "open", ends = "both", angle = 90)

################################
#
#'@section   STUDY 1
#
################################

# Create readable labels
study1.final.df <- study1.final.df %>%
  mutate(condition.label = ifelse(condition == "Digital", "digital", "paper-based"),
         resource = factor(resource, levels = c("adoption", "discontinuance")))

# Apply to whole list
sigstars.study1 <- lapply(pvals.study1, get.significance.stars)

############################
#
# H1b: the loss of digital resources increases stress; 
# H2b: The loss of traditional resources increases stress; 
#
############################
# Simple
study1.perceived.simple.mean.df <- summarize.study.data(study1.final.df, "stress.delta.simple")  # Summarize mean and SE for plotting

#Plot mean
p.study1.perceived.simple.mean <-   
  ggplot(study1.perceived.simple.mean.df,
         aes(x = resource, y = mean, fill = condition.label)) +
  geom_bar(stat = "identity", color = cbPalette[4], position = position_dodge(width = 0.9), alpha = 0.5) +
  scale_fill_manual(values = c("DIGITAL" = cbPalette[2], "TRADITIONAL" = cbPalette[2]), guide = "none") +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                width = 0.2, position = position_dodge(width = 0.9)) +
  labs(x = "", y = "delta perceived stress") +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold", family = "latex"),
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +
  facet_grid(. ~ condition.label, switch = "x") +
  
  # DIGITAL: gain vs loss
  geom_segment(data = subset(study1.perceived.simple.mean.df, condition.label == "DIGITAL"),
               aes(x = 1, xend = 1, yend = (study1.perceived.simple.mean.df %>% 
                                              subset(condition.label == "DIGITAL" & resource == "gain") %>%
                                              pull(mean)) , y = 45),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) + 
  geom_segment(data = subset(study1.perceived.simple.mean.df, condition.label == "DIGITAL"),
               aes(x = 1, xend = 2, y = 45 , yend = 45),
               color = cbPalette[6], linewidth = 0.75) +  
  geom_segment(data = subset(study1.perceived.simple.mean.df, condition.label == "DIGITAL"),
               aes(x = 2, xend = 2, yend = (study1.perceived.simple.mean.df %>% 
                                              subset(condition.label == "DIGITAL" & resource == "loss") %>%
                                              pull(mean)) , y = 45),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single)+
  geom_text(data = subset(study1.perceived.simple.mean.df, condition.label == "DIGITAL"),
            aes(x = 1.5, y = 47, label = paste0("H1b ", sigstars.study1$h1b.simple.perceived)),
            color = cbPalette[6], size = 5, family = "latex") + 
  
  # TRADITIONAL: gain vs loss
  geom_segment(data = subset(study1.perceived.simple.mean.df, condition.label == "TRADITIONAL"),
               aes(x = 1, xend = 1, yend = (study1.perceived.simple.mean.df %>% 
                                              subset(condition.label == "TRADITIONAL" & resource == "gain") %>%
                                              pull(mean)) , y = 45),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) + 
  geom_segment(data = subset(study1.perceived.simple.mean.df, condition.label == "TRADITIONAL"),
               aes(x = 1, xend = 2, y = 45 , yend = 45),
               color = cbPalette[6], linewidth = 0.75) +  
  geom_segment(data = subset(study1.perceived.simple.mean.df, condition.label == "TRADITIONAL"),
               aes(x = 2, xend = 2, yend = (study1.perceived.simple.mean.df %>% 
                                              subset(condition.label == "TRADITIONAL" & resource == "loss") %>%
                                              pull(mean)) , y = 45),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single)+
  geom_text(data = subset(study1.perceived.simple.mean.df, condition.label == "TRADITIONAL"),
            aes(x = 1.5, y = 47, label = paste0("H2b ", sigstars.study1$h2b.simple.perceived)),
            color = cbPalette[6], size = 5, family = "latex")

print(p.study1.perceived.simple.mean)

############################
# Complex
study1.perceived.complex.mean.df <- summarize.study.data(study1.final.df, "stress.delta.complex")  # Summarize mean and SE for plotting

#Plot mean
p.study1.perceived.complex.mean <-   
  ggplot(study1.perceived.complex.mean.df,
         aes(x = resource, y = mean, fill = condition.label)) +
  geom_bar(stat = "identity", color = cbPalette[4], position = position_dodge(width = 0.9), alpha = 0.5) +
  scale_fill_manual(values = c("DIGITAL" = cbPalette[2], "PAPER-BASED" = cbPalette[2]), guide = "none") +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                width = 0.2, position = position_dodge(width = 0.9)) +
  geom_point(
    aes(x = resource, y = mean, group = condition.label),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], , fill = cbPalette[4]
  ) +
  labs(x = "", y = "delta perceived stress") +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold", family = "latex"),
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +
  facet_grid(. ~ condition.label, switch = "x") +
  
    # DIGITAL: adoption vs discontinuance
    geom_segment(data = subset(study1.perceived.complex.mean.df, condition.label == "DIGITAL"),
                 aes(x = 1, xend = 1, yend = 4, y = 60),
                     color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) + 
    geom_segment(data = subset(study1.perceived.complex.mean.df, condition.label == "DIGITAL"),
               aes(x = 1, xend = 2, y = 60 , yend = 60),
               color = cbPalette[6], linewidth = 0.75) +  
    geom_segment(data = subset(study1.perceived.complex.mean.df, condition.label == "DIGITAL"),
               aes(x = 2, xend = 2, yend = -2 , y = -15),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single)+
    geom_text(data = subset(study1.perceived.complex.mean.df, condition.label == "DIGITAL"),
              aes(x = 1.5, y = 62, label = paste0("H1 ", sigstars.study1$h1.complex.perceived)),
              color = cbPalette[6], size = 5, family = "latex") +
  
  # PAPER-BASED: adoption vs discontinuance
  geom_segment(data = subset(study1.perceived.complex.mean.df, condition.label == "PAPER-BASED"),
             aes(x = 1, xend = 1, yend = 36 , y = 60),
             color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) + 
  geom_segment(data = subset(study1.perceived.complex.mean.df, condition.label == "PAPER-BASED"),
               aes(x = 1, xend = 2, y = -15 , yend = -15),
               color = cbPalette[6], linewidth = 0.75) +  
  geom_segment(data = subset(study1.perceived.complex.mean.df, condition.label == "PAPER-BASED"),
               aes(x = 2, xend = 2, yend = -2 , y = -15),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single)+
  geom_text(data = subset(study1.perceived.complex.mean.df, condition.label == "PAPER-BASED"),
            aes(x = 1.5, y = -13, label = paste0("H2 ", sigstars.study1$h2.complex.perceived)),
            color = cbPalette[6], size = 5, family = "latex")

print(p.study1.perceived.complex.mean)


################################
# STUDY 1 – DELTA PLOT (complex perceived stress)
# 2 phases: adoption vs discontinuance
################################
study1.final.df$participant.id <- rep(1:half, times = 2)
# 1) Compute participant-level deltas (discontinuance – adoption) per condition
study1.perceived.complex.delta.df <- study1.final.df %>%
  filter(resource %in% c("adoption", "discontinuance")) %>%
  select(participant.id, condition.label, resource, stress.delta.complex) %>%
  pivot_wider(names_from = resource, values_from = stress.delta.complex) %>%
  mutate(
    delta.loss = discontinuance - adoption   # effect of discontinuance vs adoption
  ) %>%
  group_by(condition.label) %>%
  reframe(
    mean.delta.loss    = mean(delta.loss, na.rm = TRUE),
    sd.delta.loss      = sd(delta.loss, na.rm = TRUE),
    std.err.delta.loss = sd(delta.loss, na.rm = TRUE) / sqrt(n()),
    n.delta.loss       = n(),
    .groups = "drop"
  )

# 2) Get coordinates for the “difference bars” (adoption -> discontinuance)
#    using your mean plot summary (study1.perceived.complex.mean.df)
study1.perceived.complex.delta.coordinate.df <- study1.perceived.complex.mean.df %>%
  select(condition.label, resource, mean, sd) %>%
  pivot_wider(names_from = resource, values_from = c(mean, sd)) %>%
  mutate(
    # For each condition: vertical bar spanning between adoption and discontinuance
    diffbar.gain.loss.xmin = 1.25,
    diffbar.gain.loss.xmax = 1.75,
    diffbar.gain.loss.ymin = pmin(mean_adoption, mean_discontinuance),
    diffbar.gain.loss.ymax = pmax(mean_adoption, mean_discontinuance),
    # Center of that bar (where the delta point will sit)
    y.center.gain.loss = (diffbar.gain.loss.ymin + diffbar.gain.loss.ymax) / 2,
    x.center.gain.loss = (diffbar.gain.loss.xmin + diffbar.gain.loss.xmax) / 2
  ) %>%
  left_join(
    study1.perceived.complex.delta.df %>%
      select(condition.label, mean.delta.loss, sd.delta.loss),
    by = "condition.label"
  )

# 3) X mapping and labels for the bar background (same logic as Study 2/3)
study1.perceived.complex.mean.df <- study1.perceived.complex.mean.df %>%
  mutate(
    x = factor(paste(resource, condition.label, sep = "_"),
               levels = c("adoption_digital", "discontinuance_digital",
                          "adoption_paper-based", "discontinuance_paper-based")),
    x.label = c("adoption", "discontinuance",
                "adoption", "discontinuance")
  )

# 4) Common y-limits so mean and delta plots are consistent
common.ylims.study1.perceived.complex <- (function(df, mean_col = "mean", sd_col = "sd",
                                                   pad_top = 0.25, pad_bottom = 0.15) {
  y_min <- min(df[[mean_col]] - df[[sd_col]], na.rm = TRUE)
  y_max <- max(df[[mean_col]] + df[[sd_col]], na.rm = TRUE)
  span  <- y_max - y_min
  c(y_min - pad_bottom * span, y_max + pad_top * span)
})(study1.perceived.complex.mean.df)

# y positions for H1/H2 labels
ymax.delta  <- max(study1.perceived.complex.delta.coordinate.df$y.center.gain.loss +
                     study1.perceived.complex.delta.coordinate.df$sd.delta.loss,
                   na.rm = TRUE) * 1.1
ytext.delta <- max(study1.perceived.complex.delta.coordinate.df$y.center.gain.loss +
                     study1.perceived.complex.delta.coordinate.df$sd.delta.loss,
                   na.rm = TRUE) * 1.2

# y-position for the horizontal arrow & label between rectangles
y_arrow <- max(study1.perceived.complex.delta.coordinate.df$diffbar.gain.loss.ymax,
               na.rm = TRUE) * 1.1
y_arrow_text <- max(study1.perceived.complex.delta.coordinate.df$diffbar.gain.loss.ymax,
                    na.rm = TRUE) * 1.2

# 5) Final delta plot
p.study1.perceived.complex.delta <-
  ggplot(study1.perceived.complex.mean.df,
         aes(x = x, y = mean, fill = condition.label)) +
  scale_y_continuous(limits = common.ylims.study1.perceived.complex,
                     breaks = pretty(common.ylims.study1.perceived.complex, n = 5),
                     expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = common.ylims.study1.perceived.complex, clip = "off") +
  geom_bar(stat = "identity",
           color = cbPalette[2],
           position = position_dodge(width = 0.9),
           alpha = 0.5) +
  scale_fill_manual(values = c("digital" = cbPalette[1],
                               "paper-based" = cbPalette[1]),
                    guide = "none") +
  scale_x_discrete(labels = setNames(study1.perceived.complex.mean.df$x.label,
                                     study1.perceived.complex.mean.df$x)) +
  labs(x = "", y = "delta perceived stress") +
  theme(panel.grid.major   = element_blank(),
        panel.grid.minor   = element_blank(),
        panel.background   = element_blank(),
        strip.background   = element_blank(),
        strip.placement    = "outside",
        strip.text.x       = element_text(size = 20, face = "bold"),
        axis.line          = element_line(colour = "black"),
        plot.title         = element_text(size = 26, face = "bold", hjust = 0.5),
        text               = element_text(size = 24, family = "latex")) +
  
  # ---------- DIGITAL: adoption → discontinuance ----------
geom_rect(data = subset(study1.perceived.complex.delta.coordinate.df,
                        condition.label == "digital"),
          aes(xmin = 1.25, xmax = 1.75,
              ymin = diffbar.gain.loss.ymin,
              ymax = diffbar.gain.loss.ymax),
          fill = cbPalette[2], color = "black", inherit.aes = FALSE) +
  geom_point(
    data = subset(study1.perceived.complex.delta.coordinate.df,
                  condition.label == "digital"),
    aes(x = 1.5, y = y.center.gain.loss),
    shape = 21, size = 2, color = cbPalette[4], fill = cbPalette[4],
    inherit.aes = FALSE
  ) +
  geom_errorbar(data = subset(study1.perceived.complex.delta.coordinate.df,
                              condition.label == "digital"),
                aes(x = 1.5,
                    ymin = y.center.gain.loss - sd.delta.loss,
                    ymax = y.center.gain.loss + sd.delta.loss),
                width = 0.1, inherit.aes = FALSE) +
  
  # ---------- PAPER-BASED: adoption → discontinuance ----------
geom_rect(data = subset(study1.perceived.complex.delta.coordinate.df,
                        condition.label == "paper-based"),
          aes(xmin = 3.25, xmax = 3.75,
              ymin = diffbar.gain.loss.ymin,
              ymax = diffbar.gain.loss.ymax),
          fill = cbPalette[2], color = "black", inherit.aes = FALSE) +
  geom_point(
    data = subset(study1.perceived.complex.delta.coordinate.df,
                  condition.label == "paper-based"),
    aes(x = 3.5, y = y.center.gain.loss),
    shape = 21, size = 2, color = cbPalette[4], fill = cbPalette[4],
    inherit.aes = FALSE
  ) +
  geom_errorbar(data = subset(study1.perceived.complex.delta.coordinate.df,
                              condition.label == "paper-based"),
                aes(x = 3.5,
                    ymin = y.center.gain.loss - sd.delta.loss,
                    ymax = y.center.gain.loss + sd.delta.loss),
                width = 0.1, inherit.aes = FALSE) +
  
  # ---------- CROSS-CONDITION DELTA: arrow + H3 label ----------
  geom_segment(aes(x = 1.5, xend = 1.5, yend = y_arrow , y = 50),
                          color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(aes(x = 1.5, xend = 3.5, y = 50, yend = 50),
                          color = cbPalette[6], linewidth = 0.75) +
  geom_segment(aes(x = 3.5, xend = 3.5, yend = 36, y = 50),
                          color = cbPalette[6], linewidth = 0.75, arrow = arrow_single)+  
  
  geom_text(aes(x = 2.5, y = 53,
                label = "H3 ***"),
            color = cbPalette[6],
            size = 5,
            family = "latex",
            inherit.aes = FALSE)

print(p.study1.perceived.complex.delta)


# Save the plot to a PDF file
ggsave(file.path(artwork.dir, "p.study1.perceived.simple.mean.pdf"), plot = p.study1.perceived.simple.mean, width = 20, height = 20, units = "cm") 
ggsave(file.path(artwork.dir, "p.study1.perceived.complex.mean.pdf"), plot = p.study1.perceived.complex.mean, width = 20, height = 20, units = "cm")
ggsave(file.path(artwork.dir, "p.study1.perceived.complex.delta.pdf"), plot = p.study1.perceived.complex.delta, width = 20, height = 20, units = "cm")


################################
#
#' @section STUDY 2
#
################################

# Create readable labels
study2.final.df <- study2.final.df %>%
  mutate(condition.label = ifelse(condition == "Digital", "digital", "paper-based"),
         resource = factor(resource, levels = c("lack", "gain", "loss")))

# Apply to whole list
sigstars.study2 <- lapply(pvals.study2, get.significance.stars)

############################
#
# H3a: The gain of digital resources reduces stress; 
# H3b: the loss of digital resources increases stress;
# H4a: The gain of traditional resources increases stress; 
# H4b: The loss of traditional resources increases stress; 
#
############################
# Cortisol
study2.cortisol.mean.df <- summarize.study.data(study2.final.df, "AUCi.cortisol")  # Summarize mean and SD for plotting

study2.cortisol.mean.df$resource.label <- factor(
  study2.cortisol.mean.df$resource,
  levels = c("lack", "gain", "loss"),
  labels = c("absence", "adoption", "discontinuance")
)

#Compute scaling for consistency between mean, and delta plots
common.ylims.cortisol <- (function(df, mean_col = "mean", sd_col = "sd",
                          pad_top = 0.2, pad_bottom = 0.2) {
  y_min <- min(df[[mean_col]] - df[[sd_col]], na.rm = TRUE)
  y_max <- max(df[[mean_col]] + df[[sd_col]], na.rm = TRUE)
  span  <- y_max - y_min
  c(y_min - pad_bottom*span, y_max + pad_top*span)
})(study2.cortisol.mean.df)

#Plot mean
# y-positions for brackets/text (auto-scale to your data)
ymax  <- max(study2.cortisol.mean.df$mean + study2.cortisol.mean.df$sd, na.rm = TRUE) * 1.15
ytext <- max(study2.cortisol.mean.df$mean + study2.cortisol.mean.df$sd, na.rm = TRUE) * 1.2

p.study2.cortisol.mean <-
  ggplot(study2.cortisol.mean.df,
         aes(x = resource.label, y = mean, fill = condition.label)) +
  scale_y_continuous(limits = common.ylims.cortisol,
                     breaks = pretty(common.ylims.cortisol, n = 5),
                     expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = common.ylims.cortisol, clip = "off") +
  geom_bar(stat = "identity", color = cbPalette[4], position = position_dodge(width = 0.9), alpha = 0.5) +
  scale_fill_manual(values = c("digital" = cbPalette[2], "paper-based" = cbPalette[2]), guide = "none") +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                width = 0.2, position = position_dodge(width = 0.9)) +
  geom_point(
    data = study2.cortisol.mean.df,
    aes(x = resource.label, y = mean, group = condition.label),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], , fill = cbPalette[4]
  ) +
  labs(x = "", y = expression(AUCi[cortisol])) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold", family = "latex"),
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +
  facet_grid(. ~ condition.label, switch = "x") +
  
  # ---------- DIGITAL panel: H3a (absence vs adoption) ----------
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "digital"),
             aes(x = 1, xend = 1.9, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "digital"),
               aes(x = 1, xend = 1, y = ymax,
                   yend = (mean[resource == "lack" & condition.label == "digital"]+sd[resource == "lack" & condition.label == "digital"])+0.02),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "digital"),
               aes(x = 1.9, xend = 1.9, y = ymax,
                   yend = (mean[resource == "gain" & condition.label == "digital"]+sd[resource == "gain" & condition.label == "digital"]+0.02)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study2.cortisol.mean.df, condition.label == "digital"),
            aes(x = 1.45, y = ytext,
                label = paste0("H3a ", sigstars.study2[["h1a.cortisol"]])),
            color = cbPalette[6], size = 5, family = "latex") +
  
  # ---------- DIGITAL panel: H3b (adoption vs discontinuance) ----------
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "digital"),
             aes(x = 2.1, xend = 3, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "digital"),
               aes(x = 2.1, xend = 2.1, y = ymax,
                   yend = (mean[resource == "gain" & condition.label == "digital"]+sd[resource == "gain" & condition.label == "digital"]+0.02)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "digital"),
               aes(x = 3, xend = 3, y = ymax,
                   yend = (mean[resource == "loss" & condition.label == "digital"]+sd[resource == "loss" & condition.label == "digital"]+0.02)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study2.cortisol.mean.df, condition.label == "digital"),
            aes(x = 2.55, y = ytext,
                label = paste0("H3b ", sigstars.study2[["h1b.cortisol"]])),
            color = cbPalette[6], size = 5, family = "latex") +
  
  # ---------- PAPER-BASED panel: H4a (absence vs adoption) ----------
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "paper-based"),
             aes(x = 1, xend = 1.9, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "paper-based"),
               aes(x = 1, xend = 1, y = ymax,
                   yend = (mean[resource == "lack" & condition.label == "paper-based"]+sd[resource == "lack" & condition.label == "paper-based"]+0.02)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "paper-based"),
               aes(x = 1.9, xend = 1.9, y = ymax,
                   yend = (mean[resource == "gain" & condition.label == "paper-based"]+sd[resource == "gain" & condition.label == "paper-based"]+0.02)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study2.cortisol.mean.df, condition.label == "paper-based"),
            aes(x = 1.45, y = ytext,
                label = paste0("H4a ", sigstars.study2[["h2a.cortisol"]])),
            color = cbPalette[6], size = 5, family = "latex") +
  
  # ---------- PAPER-BASED panel: H4b (adoption vs discontinuance) ----------
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "paper-based"),
             aes(x = 2.1, xend = 3, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "paper-based"),
               aes(x = 2.1, xend = 2.1, y = ymax,
                   yend = (mean[resource == "gain" & condition.label == "paper-based"]+sd[resource == "gain" & condition.label == "paper-based"]+0.02)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study2.cortisol.mean.df, condition.label == "paper-based"),
               aes(x = 3, xend = 3, y = ymax,
                   yend = (mean[resource == "loss" & condition.label == "paper-based"]+sd[resource == "loss" & condition.label == "paper-based"]+0.02)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study2.cortisol.mean.df, condition.label == "paper-based"),
            aes(x = 2.55, y = ytext,
                label = paste0("H4b ", sigstars.study2[["h2b.cortisol"]])),
            color = cbPalette[6], size = 5, family = "latex")

print(p.study2.cortisol.mean)

############################
# Perceived
study2.perceived.mean.df <- summarize.study.data(study2.final.df, "AUCi.perceived")  # Summarize mean and SE for plotting

study2.perceived.mean.df$resource.label <- factor(
  study2.perceived.mean.df$resource,
  levels = c("lack", "gain", "loss"),
  labels = c("absence", "adoption", "discontinuance")
)

#Compute scaling for consistency between mean, and delta plots
common.ylims.perceived <- (function(df, mean_col = "mean", sd_col = "sd",
                                   pad_top = 0.3, pad_bottom = 0.1) {
  y_min <- min(df[[mean_col]] - df[[sd_col]], na.rm = TRUE)
  y_max <- max(df[[mean_col]] + df[[sd_col]], na.rm = TRUE)
  span  <- y_max - y_min
  c(y_min - pad_bottom*span, y_max + pad_top*span)
})(study2.perceived.mean.df)

#Plot mean
# y-positions for brackets/text (auto-scale to your data)
ymax  <- max(study2.perceived.mean.df$mean + study2.perceived.mean.df$sd, na.rm = TRUE) * 1.15
ytext <- max(study2.perceived.mean.df$mean + study2.perceived.mean.df$sd, na.rm = TRUE) * 1.2

p.study2.perceived.mean <-
  ggplot(study2.perceived.mean.df,
         aes(x = resource.label, y = mean, fill = condition.label)) +
  scale_y_continuous(limits = common.ylims.perceived,
                     breaks = pretty(common.ylims.perceived, n = 5),
                     expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = common.ylims.perceived, clip = "off") +
  geom_bar(stat = "identity", color = cbPalette[4], position = position_dodge(width = 0.9), alpha = 0.5) +
  scale_fill_manual(values = c("digital" = cbPalette[2], "paper-based" = cbPalette[2]), guide = "none") +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                width = 0.2, position = position_dodge(width = 0.9)) +
  geom_point(
    data = study2.perceived.mean.df,
    aes(x = resource.label, y = mean, group = condition.label),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], , fill = cbPalette[4]
  ) +
  labs(x = "", y = expression(AUCi[perceived])) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold", family = "latex"),
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +
  facet_grid(. ~ condition.label, switch = "x") +
  
  # ---------- DIGITAL panel: H3a (absence vs adoption) ----------
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "digital"),
             aes(x = 1, xend = 1.9, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "digital"),
               aes(x = 1, xend = 1, y = ymax,
                   yend = (mean[resource == "lack" & condition.label == "digital"]+sd[resource == "lack" & condition.label == "digital"])+0.6),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "digital"),
               aes(x = 1.9, xend = 1.9, y = ymax,
                   yend = (mean[resource == "gain" & condition.label == "digital"]+sd[resource == "gain" & condition.label == "digital"]+0.6)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study2.perceived.mean.df, condition.label == "digital"),
            aes(x = 1.45, y = ytext,
                label = paste0("H3a ", sigstars.study2[["h1a.perceived"]])),
            color = cbPalette[6], size = 5, family = "latex") +
  
  # ---------- DIGITAL panel: H3b (adoption vs discontinuance) ----------
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "digital"),
             aes(x = 2.1, xend = 3, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "digital"),
               aes(x = 2.1, xend = 2.1, y = ymax,
                   yend = (mean[resource == "gain" & condition.label == "digital"]+sd[resource == "gain" & condition.label == "digital"]+0.6)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "digital"),
               aes(x = 3, xend = 3, y = ymax,
                   yend = (mean[resource == "loss" & condition.label == "digital"]+sd[resource == "loss" & condition.label == "digital"]+0.6)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study2.perceived.mean.df, condition.label == "digital"),
            aes(x = 2.55, y = ytext,
                label = paste0("H3b ", sigstars.study2[["h1b.perceived"]])),
            color = cbPalette[6], size = 5, family = "latex") +
  
  # ---------- PAPER-BASED panel: H4a (absence vs adoption) ----------
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "paper-based"),
             aes(x = 1, xend = 1.9, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "paper-based"),
               aes(x = 1, xend = 1, y = ymax,
                   yend = (mean[resource == "lack" & condition.label == "paper-based"]+sd[resource == "lack" & condition.label == "paper-based"]+0.6)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "paper-based"),
               aes(x = 1.9, xend = 1.9, y = ymax,
                   yend = (mean[resource == "gain" & condition.label == "paper-based"]+sd[resource == "gain" & condition.label == "paper-based"]+0.6)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study2.perceived.mean.df, condition.label == "paper-based"),
            aes(x = 1.45, y = ytext,
                label = paste0("H4a ", sigstars.study2[["h2a.perceived"]])),
            color = cbPalette[6], size = 5, family = "latex") +
  
  # ---------- PAPER-BASED panel: H4b (adoption vs discontinuance) ----------
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "paper-based"),
             aes(x = 2.1, xend = 3, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "paper-based"),
               aes(x = 2.1, xend = 2.1, y = ymax,
                   yend = (mean[resource == "gain" & condition.label == "paper-based"]+sd[resource == "gain" & condition.label == "paper-based"]+0.6)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study2.perceived.mean.df, condition.label == "paper-based"),
               aes(x = 3, xend = 3, y = ymax,
                   yend = (mean[resource == "loss" & condition.label == "paper-based"]+sd[resource == "loss" & condition.label == "paper-based"]+0.6)),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study2.perceived.mean.df, condition.label == "paper-based"),
            aes(x = 2.55, y = ytext,
                label = paste0("H4b ", sigstars.study2[["h2b.perceived"]])),
            color = cbPalette[6], size = 5, family = "latex")

print(p.study2.perceived.mean)


############################
#
# H3c: The decrease in stress due to the gain of digital resources is smaller than the increase in stress due to the loss of digital resources. 
# H4c: The increase in stress due to the gain of traditional resources is smaller than the increase in stress due to the loss of traditional resources. 
# H5: The stress reduction associated with the gain of digital resources is smaller than the stress increase associated with the gain of traditional resources.
# H6: The stress increase associated with the loss of digital resources is larger than the stress increase associated with the loss of traditional resources. 
#
############################
# Cortisol
study2.cortisol.delta.df <- study2.final.df %>%
  filter(resource %in% c("lack", "gain", "loss")) %>%
  select(participant.id, condition.label, resource, AUCi.cortisol) %>%
  pivot_wider(names_from = resource, values_from = AUCi.cortisol) %>%
  mutate(
    delta.gain = lack - gain,
    delta.loss = loss - gain
  ) %>% 
  group_by(condition.label) %>%
  reframe(
    mean.delta.gain = mean(delta.gain, na.rm = TRUE),
    std.err.delta.gain = sd(delta.gain, na.rm = TRUE) / sqrt(n()),
    sd.delta.gain = sd(delta.gain, na.rm = TRUE),
    n.delta.gain = n(),
    
    mean.delta.loss = mean(delta.loss, na.rm = TRUE),
    std.err.delta.loss = sd(delta.loss, na.rm = TRUE) / sqrt(n()),
    sd.delta.loss = sd(delta.loss, na.rm = TRUE),
    n.delta.loss = n(),
    
    .groups = "drop"
  )

# Compute comparison bars directly from study2.cortisol.df
study2.cortisol.delta.coordinate.df <- study2.cortisol.mean.df %>%
  filter(resource %in% c("lack", "gain", "loss")) %>%
  select(condition.label, resource, mean, std.err) %>%
  pivot_wider(names_from = resource, values_from = c(mean, std.err)) %>%
  mutate(
    # Calculate difference bar positions (for lack vs gain)
    diffbar.lack.gain.xmin = 1.25, diffbar.lack.gain.xmax = 1.75,
    diffbar.lack.gain.ymin = pmin(mean_lack, mean_gain),
    diffbar.lack.gain.ymax = pmax(mean_lack, mean_gain),
    
    # Calculate difference bar positions (for gain vs loss)
    diffbar.gain.loss.xmin = 2.25, diffbar.gain.loss.xmax = 2.75,
    diffbar.gain.loss.ymin = pmin(mean_gain, mean_loss),
    diffbar.gain.loss.ymax = pmax(mean_gain, mean_loss),
    
    # Centers where the delta point/errorbar will sit
    y.center.lack.gain = (diffbar.lack.gain.ymin + diffbar.lack.gain.ymax) / 2,
    y.center.gain.loss = (diffbar.gain.loss.ymin + diffbar.gain.loss.ymax) / 2,
    x.center.lack.gain = (diffbar.lack.gain.xmin + diffbar.lack.gain.xmax)/2,
    x.center.gain.loss = (diffbar.gain.loss.xmin + diffbar.gain.loss.xmax)/2
  ) %>%
  left_join(
    study2.cortisol.delta.df %>%
      select(condition.label,
             mean.delta.gain,  sd.delta.gain,
             mean.delta.loss,  sd.delta.loss),
    by = "condition.label"
  )

study2.cortisol.mean.df <- study2.cortisol.mean.df %>%
  mutate(
    x = factor(paste(resource, condition.label, sep = "_"),
               levels = c("lack_digital", "gain_digital", "loss_digital",
                          "lack_paper-based", "gain_paper-based", "loss_paper-based")),
    x.label = c("absence", "adoption\ndigital", "discontinuance", "absence", "adoption\npaper-based", "discontinuance")  # 6 in total
  )

# Plot delta
# y-positions for brackets/text (auto-scale to your data)
ymax  <- max(study2.cortisol.delta.df$mean.delta.gain+ study2.cortisol.delta.df$sd.delta.gain, na.rm = TRUE) * 1
ytext <- max(study2.cortisol.delta.df$mean.delta.gain+ study2.cortisol.delta.df$sd.delta.gain, na.rm = TRUE) * 0.95
# 
p.study2.cortisol.delta <-  
  #ggplot(study2.cortisol.mean.df, aes(x = resource, y = mean, fill = condition.label)) +
  ggplot(study2.cortisol.mean.df, aes(x = x, y = mean, fill = condition.label)) +
  scale_y_continuous(limits = common.ylims.cortisol,
                     breaks = pretty(common.ylims.cortisol, n = 5),
                     expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = common.ylims.cortisol, clip = "off") +
  geom_bar(stat = "identity", 
           color = cbPalette[2], 
           position = position_dodge(width = 0.9), 
           alpha = 0.5) +
  scale_fill_manual(values = c("digital" = cbPalette[1], "paper-based" = cbPalette[1]), guide = "none") +
  
  scale_x_discrete(labels = setNames(study2.cortisol.mean.df$x.label, #Labels
                                     study2.cortisol.mean.df$x)) +
  labs(x = "", y = expression(AUCi[cortisol])) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold"), 
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +

  # ---------- DIGITAL panel: H3c ----------
  #Difference bar (absence to adoption)
  geom_rect(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "digital"),
            aes(xmin = 1.25, xmax = 1.75,
                ymin = diffbar.lack.gain.ymin, ymax = diffbar.lack.gain.ymax),
            fill = cbPalette[2], color = "black", inherit.aes = FALSE) +
  geom_point(
    data = subset(study2.cortisol.delta.coordinate.df, condition.label == "digital"),
    aes(x = 1.5, y = y.center.lack.gain),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], , fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "digital"),
                aes(x = 1.5,
                    ymin = y.center.lack.gain - sd.delta.gain,
                    ymax = y.center.lack.gain + sd.delta.gain),
                width = 0.1, inherit.aes = FALSE) +
  
  #Difference bar (adoption to discontinuance) 
  geom_rect(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "digital"),
            aes(xmin = 2.25, xmax = 2.75,
                ymin = diffbar.gain.loss.ymin, ymax = diffbar.gain.loss.ymax),
            fill = cbPalette[2], color = "black", inherit.aes = FALSE) + 
  geom_point(
    data = subset(study2.cortisol.delta.coordinate.df, condition.label == "digital"),
    aes(x = 2.5, y = y.center.gain.loss),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], , fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "digital"),
                aes(x = 2.5,
                    ymin = y.center.gain.loss - sd.delta.loss,
                    ymax = y.center.gain.loss + sd.delta.loss),
                width = 0.1, inherit.aes = FALSE) +
  
  #label
  geom_segment(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "digital"),
               aes( 
                 x = 1.5, xend = 1.5, 
                 y = ymax, yend = (y.center.lack.gain+sd.delta.gain[condition.label == "digital"]+0.02)),
               color = cbPalette[6], linewidth = 0.75, 
               arrow = arrow_single) +
  geom_segment(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "digital"),
               aes( 
                 x = 1.5, xend = 2.5, 
                 y = ymax, yend = ymax),
               color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "digital"),
               aes( 
                 x = 2.5, xend = 2.5, 
                 y = ymax, yend = (y.center.gain.loss+sd.delta.loss[condition.label == "digital"]+0.02)),
               color = cbPalette[6], linewidth = 0.75, 
               arrow = arrow_single) +
  geom_text(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "digital"),
            aes(x = 2, y = ytext, 
                label = paste("H3c", sigstars.study2$h1c.cortisol)),
            color = cbPalette[6], size = 5, family = "latex") +
  
  
  # ---------- PAPER-BASED panel: H4c ----------
  #Difference bar (absence to adoption)
  geom_rect(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "paper-based"),
            aes(xmin = 4.25, xmax = 4.75,
                ymin = diffbar.lack.gain.ymin, ymax = diffbar.lack.gain.ymax),
            fill = cbPalette[2], color = "black", inherit.aes = FALSE) +
  geom_point(
    data = subset(study2.cortisol.delta.coordinate.df, condition.label == "paper-based"),
    aes(x = 4.5, y = y.center.lack.gain),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], , fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "paper-based"),
                aes(x = 4.5,
                    ymin = y.center.lack.gain - sd.delta.gain,
                    ymax = y.center.lack.gain + sd.delta.gain),
                width = 0.1, inherit.aes = FALSE) +
  
  #Difference bar (adoption to discontinuance) 
  geom_rect(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "paper-based"),
            aes(xmin = 5.25, xmax = 5.75,
                ymin = diffbar.gain.loss.ymin, ymax = diffbar.gain.loss.ymax),
            fill = cbPalette[2], color = "black", inherit.aes = FALSE) + 
  geom_point(
    data = subset(study2.cortisol.delta.coordinate.df, condition.label == "paper-based"),
    aes(x = 5.5, y = y.center.gain.loss),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], , fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "paper-based"),
                aes(x = 5.5,
                    ymin = y.center.gain.loss - sd.delta.loss,
                    ymax = y.center.gain.loss + sd.delta.loss),
                width = 0.1, inherit.aes = FALSE) +
  
  #label
  geom_segment(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "paper-based"),
               aes( 
                 x = 4.5, xend = 4.5, 
                 y = ymax, yend = (y.center.lack.gain+sd.delta.gain[condition.label == "paper-based"]+0.02)),
               color = cbPalette[6], linewidth = 0.75, 
               arrow = arrow_single) +
  geom_segment(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "paper-based"),
               aes( 
                 x = 4.5, xend = 5.5, 
                 y = ymax, yend = ymax),
               color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "paper-based"),
               aes( 
                 x = 5.5, xend = 5.5, 
                 y = ymax, yend = (y.center.gain.loss+sd.delta.loss[condition.label == "paper-based"]+0.02)),
               color = cbPalette[6], linewidth = 0.75, 
               arrow = arrow_single) +
  geom_text(data = subset(study2.cortisol.delta.coordinate.df, condition.label == "paper-based"),
            aes(x = 5, y = ytext, 
                label = paste("H4c", sigstars.study2$h2c.cortisol)),
            color = cbPalette[6], size = 5, family = "latex") 
  
  # H3: lack-gain (DIGITAL vs TRADITIONAL)
#  geom_segment(aes(x = 1.5, xend = 4.5, y = 0.38, yend = 0.38),
#               color = cbPalette[7], linewidth = 0.75, inherit.aes = FALSE) +
#  geom_segment(aes(x = 1.5, xend = 1.5, y = 0.38, yend = study2.cortisol.mean.df$mean[study2.cortisol.mean.df$x == "lack_digital"]),
#               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
#  geom_segment(aes(x = 4.5, xend = 4.5, y = 0.38, yend = study2.cortisol.mean.df$mean[study2.cortisol.mean.df$x == "lack_paper-based"]),
#               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
#  geom_text(aes(x = 3, y = 0.40,
#                label = paste0("H5 ", sigstars.study2$h3.cortisol)),
#            color = cbPalette[7], size = 5, family = "latex", inherit.aes = FALSE) +
  
  # H4: loss-gain (DIGITAL vs TRADITIONAL)
#  geom_segment(aes(x = 2.5, xend = 5.5, y = 0.46, yend = 0.46),
#               color = cbPalette[7], linewidth = 0.75, inherit.aes = FALSE) +
#  geom_segment(aes(x = 2.5, xend = 2.5, y = 0.46, yend = study2.cortisol.mean.df$mean[study2.cortisol.mean.df$x == "loss_digital"]),
#               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
#  geom_segment(aes(x = 5.5, xend = 5.5, y = 0.46, yend = study2.cortisol.mean.df$mean[study2.cortisol.mean.df$x == "loss_paper-based"]),
#               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
#  geom_text(aes(x = 4, y = 0.48,
#                label = paste0("H6 ", sigstars.study2$h4.cortisol)),
#            color = cbPalette[7], size = 5, family = "latex", inherit.aes = FALSE)

print(p.study2.cortisol.delta)

##################
# perceived
study2.perceived.delta.df <- study2.final.df %>%
  filter(resource %in% c("lack", "gain", "loss")) %>%
  select(participant.id, condition.label, resource, AUCi.perceived) %>%
  pivot_wider(names_from = resource, values_from = AUCi.perceived) %>%
  mutate(
    delta.gain = lack - gain,
    delta.loss = loss - gain
  ) %>% 
  group_by(condition.label) %>%
  reframe(
    mean.delta.gain = mean(delta.gain, na.rm = TRUE),
    std.err.delta.gain = sd(delta.gain, na.rm = TRUE) / sqrt(n()),
    sd.delta.gain = sd(delta.gain, na.rm = TRUE),
    n.delta.gain = n(),
    
    mean.delta.loss = mean(delta.loss, na.rm = TRUE),
    std.err.delta.loss = sd(delta.loss, na.rm = TRUE) / sqrt(n()),
    sd.delta.loss = sd(delta.loss, na.rm = TRUE),
    n.delta.loss = n(),
    
    .groups = "drop"
  )

# Compute comparison bars directly from study2.perceived.df
study2.perceived.delta.coordinate.df <- study2.perceived.mean.df %>%
  filter(resource %in% c("lack", "gain", "loss")) %>%
  select(condition.label, resource, mean, std.err) %>%
  pivot_wider(names_from = resource, values_from = c(mean, std.err)) %>%
  mutate(
    # Calculate difference bar positions (for lack vs gain)
    diffbar.lack.gain.xmin = 1.25, diffbar.lack.gain.xmax = 1.75,
    diffbar.lack.gain.ymin = pmin(mean_lack, mean_gain),
    diffbar.lack.gain.ymax = pmax(mean_lack, mean_gain),
    
    # Calculate difference bar positions (for gain vs loss)
    diffbar.gain.loss.xmin = 2.25, diffbar.gain.loss.xmax = 2.75,
    diffbar.gain.loss.ymin = pmin(mean_gain, mean_loss),
    diffbar.gain.loss.ymax = pmax(mean_gain, mean_loss),
    
    # Centers where the delta point/errorbar will sit
    y.center.lack.gain = (diffbar.lack.gain.ymin + diffbar.lack.gain.ymax) / 2,
    y.center.gain.loss = (diffbar.gain.loss.ymin + diffbar.gain.loss.ymax) / 2,
    x.center.lack.gain = (diffbar.lack.gain.xmin + diffbar.lack.gain.xmax)/2,
    x.center.gain.loss = (diffbar.gain.loss.xmin + diffbar.gain.loss.xmax)/2
  ) %>%
  left_join(
    study2.perceived.delta.df %>%
      select(condition.label,
             mean.delta.gain,  sd.delta.gain,
             mean.delta.loss,  sd.delta.loss),
    by = "condition.label"
  )

study2.perceived.mean.df <- study2.perceived.mean.df %>%
  mutate(
    x = factor(paste(resource, condition.label, sep = "_"),
               levels = c("lack_digital", "gain_digital", "loss_digital",
                          "lack_paper-based", "gain_paper-based", "loss_paper-based")),
    x.label = c("absence", "adoption\ndigital", "discontinuance", "absence", "adoption\npaper-based", "discontinuance")  # 6 in total
  )

# Plot delta
# y-positions for brackets/text (auto-scale to your data)
ymax  <- max(study2.perceived.delta.df$mean.delta.gain+ study2.perceived.delta.df$sd.delta.gain, na.rm = TRUE) * 1
ytext <- max(study2.perceived.delta.df$mean.delta.gain+ study2.perceived.delta.df$sd.delta.gain, na.rm = TRUE) * 0.95
# 
p.study2.perceived.delta <-  
  #ggplot(study2.perceived.mean.df, aes(x = resource, y = mean, fill = condition.label)) +
  ggplot(study2.perceived.mean.df, aes(x = x, y = mean, fill = condition.label)) +
  scale_y_continuous(limits = common.ylims.perceived,
                     breaks = pretty(common.ylims.perceived, n = 5),
                     expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = common.ylims.perceived, clip = "off") +
  geom_bar(stat = "identity", 
           color = cbPalette[2], 
           position = position_dodge(width = 0.9), 
           alpha = 0.5) +
  scale_fill_manual(values = c("digital" = cbPalette[1], "paper-based" = cbPalette[1]), guide = "none") +
  
  scale_x_discrete(labels = setNames(study2.perceived.mean.df$x.label, #Labels
                                     study2.perceived.mean.df$x)) +
  labs(x = "", y = expression(AUCi[perceived])) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold"), 
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +
  
  # ---------- DIGITAL panel: H3c ----------
#Difference bar (absence to adoption)
geom_rect(data = subset(study2.perceived.delta.coordinate.df, condition.label == "digital"),
          aes(xmin = 1.25, xmax = 1.75,
              ymin = diffbar.lack.gain.ymin, ymax = diffbar.lack.gain.ymax),
          fill = cbPalette[2], color = "black", inherit.aes = FALSE) +
  geom_point(
    data = subset(study2.perceived.delta.coordinate.df, condition.label == "digital"),
    aes(x = 1.5, y = y.center.lack.gain),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], , fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study2.perceived.delta.coordinate.df, condition.label == "digital"),
                aes(x = 1.5,
                    ymin = y.center.lack.gain - sd.delta.gain,
                    ymax = y.center.lack.gain + sd.delta.gain),
                width = 0.1, inherit.aes = FALSE) +
  
  #Difference bar (adoption to discontinuance) 
  geom_rect(data = subset(study2.perceived.delta.coordinate.df, condition.label == "digital"),
            aes(xmin = 2.25, xmax = 2.75,
                ymin = diffbar.gain.loss.ymin, ymax = diffbar.gain.loss.ymax),
            fill = cbPalette[2], color = "black", inherit.aes = FALSE) + 
  geom_point(
    data = subset(study2.perceived.delta.coordinate.df, condition.label == "digital"),
    aes(x = 2.5, y = y.center.gain.loss),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], , fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study2.perceived.delta.coordinate.df, condition.label == "digital"),
                aes(x = 2.5,
                    ymin = y.center.gain.loss - sd.delta.loss,
                    ymax = y.center.gain.loss + sd.delta.loss),
                width = 0.1, inherit.aes = FALSE) +
  
  #label
  geom_segment(data = subset(study2.perceived.delta.coordinate.df, condition.label == "digital"),
               aes( 
                 x = 1.5, xend = 1.5, 
                 y = ymax, yend = (y.center.lack.gain+sd.delta.gain[condition.label == "digital"]+0.6)),
               color = cbPalette[6], linewidth = 0.75, 
               arrow = arrow_single) +
  geom_segment(data = subset(study2.perceived.delta.coordinate.df, condition.label == "digital"),
               aes( 
                 x = 1.5, xend = 2.5, 
                 y = ymax, yend = ymax),
               color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.perceived.delta.coordinate.df, condition.label == "digital"),
               aes( 
                 x = 2.5, xend = 2.5, 
                 y = ymax, yend = (y.center.gain.loss+sd.delta.loss[condition.label == "digital"]+0.6)),
               color = cbPalette[6], linewidth = 0.75, 
               arrow = arrow_single) +
  geom_text(data = subset(study2.perceived.delta.coordinate.df, condition.label == "digital"),
            aes(x = 2, y = ytext, 
                label = paste("H3c", sigstars.study2$h1c.perceived)),
            color = cbPalette[6], size = 5, family = "latex") +
  
  
  # ---------- PAPER-BASED panel: H4c ----------
#Difference bar (absence to adoption)
geom_rect(data = subset(study2.perceived.delta.coordinate.df, condition.label == "paper-based"),
          aes(xmin = 4.25, xmax = 4.75,
              ymin = diffbar.lack.gain.ymin, ymax = diffbar.lack.gain.ymax),
          fill = cbPalette[2], color = "black", inherit.aes = FALSE) +
  geom_point(
    data = subset(study2.perceived.delta.coordinate.df, condition.label == "paper-based"),
    aes(x = 4.5, y = y.center.lack.gain),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], , fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study2.perceived.delta.coordinate.df, condition.label == "paper-based"),
                aes(x = 4.5,
                    ymin = y.center.lack.gain - sd.delta.gain,
                    ymax = y.center.lack.gain + sd.delta.gain),
                width = 0.1, inherit.aes = FALSE) +
  
  #Difference bar (adoption to discontinuance) 
  geom_rect(data = subset(study2.perceived.delta.coordinate.df, condition.label == "paper-based"),
            aes(xmin = 5.25, xmax = 5.75,
                ymin = diffbar.gain.loss.ymin, ymax = diffbar.gain.loss.ymax),
            fill = cbPalette[2], color = "black", inherit.aes = FALSE) + 
  geom_point(
    data = subset(study2.perceived.delta.coordinate.df, condition.label == "paper-based"),
    aes(x = 5.5, y = y.center.gain.loss),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], , fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study2.perceived.delta.coordinate.df, condition.label == "paper-based"),
                aes(x = 5.5,
                    ymin = y.center.gain.loss - sd.delta.loss,
                    ymax = y.center.gain.loss + sd.delta.loss),
                width = 0.1, inherit.aes = FALSE) +
  
  #label
  geom_segment(data = subset(study2.perceived.delta.coordinate.df, condition.label == "paper-based"),
               aes( 
                 x = 4.5, xend = 4.5, 
                 y = ymax, yend = (y.center.lack.gain+sd.delta.gain[condition.label == "paper-based"]+0.6)),
               color = cbPalette[6], linewidth = 0.75, 
               arrow = arrow_single) +
  geom_segment(data = subset(study2.perceived.delta.coordinate.df, condition.label == "paper-based"),
               aes( 
                 x = 4.5, xend = 5.5, 
                 y = ymax, yend = ymax),
               color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study2.perceived.delta.coordinate.df, condition.label == "paper-based"),
               aes( 
                 x = 5.5, xend = 5.5, 
                 y = ymax, yend = (y.center.gain.loss+sd.delta.loss[condition.label == "paper-based"]+0.6)),
               color = cbPalette[6], linewidth = 0.75, 
               arrow = arrow_single) +
  geom_text(data = subset(study2.perceived.delta.coordinate.df, condition.label == "paper-based"),
            aes(x = 5, y = ytext, 
                label = paste("H4c", sigstars.study2$h2c.perceived)),
            color = cbPalette[6], size = 5, family = "latex") 

# H3: lack-gain (DIGITAL vs TRADITIONAL)
#  geom_segment(aes(x = 1.5, xend = 4.5, y = 0.38, yend = 0.38),
#               color = cbPalette[7], linewidth = 0.75, inherit.aes = FALSE) +
#  geom_segment(aes(x = 1.5, xend = 1.5, y = 0.38, yend = study2.perceived.mean.df$mean[study2.perceived.mean.df$x == "lack_digital"]),
#               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
#  geom_segment(aes(x = 4.5, xend = 4.5, y = 0.38, yend = study2.perceived.mean.df$mean[study2.perceived.mean.df$x == "lack_paper-based"]),
#               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
#  geom_text(aes(x = 3, y = 0.40,
#                label = paste0("H5 ", sigstars.study2$h3.perceived)),
#            color = cbPalette[7], size = 5, family = "latex", inherit.aes = FALSE) +

# H4: loss-gain (DIGITAL vs TRADITIONAL)
#  geom_segment(aes(x = 2.5, xend = 5.5, y = 0.46, yend = 0.46),
#               color = cbPalette[7], linewidth = 0.75, inherit.aes = FALSE) +
#  geom_segment(aes(x = 2.5, xend = 2.5, y = 0.46, yend = study2.perceived.mean.df$mean[study2.perceived.mean.df$x == "loss_digital"]),
#               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
#  geom_segment(aes(x = 5.5, xend = 5.5, y = 0.46, yend = study2.perceived.mean.df$mean[study2.perceived.mean.df$x == "loss_paper-based"]),
#               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
#  geom_text(aes(x = 4, y = 0.48,
#                label = paste0("H6 ", sigstars.study2$h4.perceived)),
#            color = cbPalette[7], size = 5, family = "latex", inherit.aes = FALSE)

print(p.study2.perceived.delta)


# Save the plot to a PDF file
ggsave(file.path(artwork.dir, "p.study2.cortisol.mean.pdf"), plot = p.study2.cortisol.mean, width = 30, height = 20, units = "cm") 
ggsave(file.path(artwork.dir, "p.study2.perceived.mean.pdf"), plot = p.study2.perceived.mean, width = 30, height = 20, units = "cm")

ggsave(file.path(artwork.dir, "p.study2.cortisol.delta.pdf"), plot = p.study2.cortisol.delta, width = 30, height = 20, units = "cm") 
ggsave(file.path(artwork.dir, "p.study2.perceived.delta.pdf"), plot = p.study2.perceived.delta, width = 30, height = 20, units = "cm")

remove(study2.cortisol.mean.df, study2.perceived.mean.df, study2.cortisol.delta.df, study2.perceived.delta.df, study2.cortisol.delta.coordinate.df, study2.perceived.delta.coordinate.df) # clean workspace

################################
#
#'@section   STUDY 3
#
################################

# Create readable labels
study3.final.df <- study3.final.df %>%
  mutate(condition.label = ifelse(condition == "Digital", "DIGITAL", "TRADITIONAL"),
         resource = factor(resource, levels = c("gain", "loss")))

# Apply to whole list
sigstars.study3 <- lapply(pvals.study3, get.significance.stars)

############################
#
# H3b: the loss of digital resources increases stress; 
# H4b: The loss of traditional resources increases stress; 
#
############################
# Cortisol
study3.cortisol.mean.df <- summarize.study.data(study3.final.df, "AUCi.cortisol")  # Summarize mean and SE for plotting

study3.cortisol.mean.df <- study3.cortisol.mean.df %>%
  filter(!is.na(resource)) %>%        # drop NA resource rows
  mutate(
    condition.label = case_when(
      condition.label == "DIGITAL" ~ "digital",
      condition.label == "TRADITIONAL" ~ "paper-based",
      TRUE ~ resource
    ),
    resource.label = case_when(
      resource == "gain" ~ "adoption",
      resource == "loss" ~ "discontinuance",
      TRUE ~ resource
    ))

# --- Compute common scaling for mean and delta plots ---
common.ylims.cortisol <- (function(df, mean_col = "mean", sd_col = "sd",
                                   pad_top = 0.40, pad_bottom = 0.25) {
  y_min <- min(df[[mean_col]] - df[[sd_col]], na.rm = TRUE)
  y_max <- max(df[[mean_col]] + df[[sd_col]], na.rm = TRUE)
  span  <- y_max - y_min
  c(y_min - pad_bottom*span, y_max + pad_top*span)
})(study3.cortisol.mean.df)

# Y-positions for bracket and text (same spirit as Study 2)
ymax  <- max(study3.cortisol.mean.df$mean + study3.cortisol.mean.df$sd, na.rm = TRUE) * 1.5
ytext <- max(study3.cortisol.mean.df$mean + study3.cortisol.mean.df$sd, na.rm = TRUE) * 1.6

# Explicit plot (no function call)
p.study3.cortisol.mean <-
  ggplot(study3.cortisol.mean.df,
         aes(x = resource.label, y = mean, fill = condition.label)) +
  scale_y_continuous(limits = common.ylims.cortisol,
                     breaks = pretty(common.ylims.cortisol, n = 5),
                     expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = common.ylims.cortisol, clip = "off") +
  geom_bar(stat = "identity", color = cbPalette[4],
           position = position_dodge(width = 0.9), alpha = 0.5) +
  scale_fill_manual(values = c("digital" = cbPalette[2], "paper-based" = cbPalette[2]),
                    guide = "none") +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                width = 0.2, position = position_dodge(width = 0.9)) +
  geom_point(
    data = study3.cortisol.mean.df,
    aes(x = resource.label, y = mean, group = condition.label),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], fill = cbPalette[4]
  ) +
  labs(x = "", y = expression(AUCi[cortisol])) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold", family = "latex"),
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +
  facet_grid(. ~ condition.label, switch = "x") +
  
  # ---------- DIGITAL panel: gain vs loss ----------
geom_segment(data = subset(study3.cortisol.mean.df, condition.label == "digital"),
             aes(x = 1, xend = 2, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study3.cortisol.mean.df, condition.label == "digital"),
               aes(x = 1, xend = 1, y = ymax,
                   yend = mean[resource == "gain" & condition.label == "digital"] + 
                     sd[resource == "gain" & condition.label == "digital"] + 0.02),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study3.cortisol.mean.df, condition.label == "digital"),
               aes(x = 2, xend = 2, y = ymax,
                   yend = mean[resource == "loss" & condition.label == "digital"] +
                     sd[resource == "loss" & condition.label == "digital"] + 0.02),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study3.cortisol.mean.df, condition.label == "digital"),
            aes(x = 1.5, y = ytext,
                label = paste0("H3b ", sigstars.study3[["h1b.cortisol"]])),
            color = cbPalette[6], size = 5, family = "latex") +
  
  # ---------- PAPER-BASED panel: gain vs loss ----------
geom_segment(data = subset(study3.cortisol.mean.df, condition.label == "paper-based"),
             aes(x = 1, xend = 2, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study3.cortisol.mean.df, condition.label == "paper-based"),
               aes(x = 1, xend = 1, y = ymax,
                   yend = mean[resource == "gain" & condition.label == "paper-based"] + 
                     sd[resource == "gain" & condition.label == "paper-based"] + 0.02),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study3.cortisol.mean.df, condition.label == "paper-based"),
               aes(x = 2, xend = 2, y = ymax,
                   yend = mean[resource == "loss" & condition.label == "paper-based"] +
                     sd[resource == "loss" & condition.label == "paper-based"] + 0.02),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study3.cortisol.mean.df, condition.label == "paper-based"),
            aes(x = 1.5, y = ytext,
                label = paste0("H4b ", sigstars.study3[["h2b.cortisol"]])),
            color = cbPalette[6], size = 5, family = "latex")

print(p.study3.cortisol.mean)

############################
# perceived
study3.perceived.mean.df <- summarize.study.data(study3.final.df, "AUCi.perceived")  # Summarize mean and SE for plotting

study3.perceived.mean.df <- study3.perceived.mean.df %>%
  filter(!is.na(resource)) %>%        # drop NA resource rows
  mutate(
    condition.label = case_when(
      condition.label == "DIGITAL" ~ "digital",
      condition.label == "TRADITIONAL" ~ "paper-based",
      TRUE ~ resource
    ),
    resource.label = case_when(
      resource == "gain" ~ "adoption",
      resource == "loss" ~ "discontinuance",
      TRUE ~ resource
    ))

# --- Compute common scaling for mean and delta plots ---
common.ylims.perceived <- (function(df, mean_col = "mean", sd_col = "sd",
                                    pad_top = 0.30, pad_bottom = 0.10) {
  y_min <- min(df[[mean_col]] - df[[sd_col]], na.rm = TRUE)
  y_max <- max(df[[mean_col]] + df[[sd_col]], na.rm = TRUE)
  span  <- y_max - y_min
  c(y_min - pad_bottom*span, y_max + pad_top*span)
})(study3.perceived.mean.df)

# Y-positions for bracket and text (same spirit as Study 2)
ymax  <- max(study3.perceived.mean.df$mean + study3.perceived.mean.df$sd, na.rm = TRUE) * 1.3
ytext <- max(study3.perceived.mean.df$mean + study3.perceived.mean.df$sd, na.rm = TRUE) * 1.4

# Explicit plot (no function call)
p.study3.perceived.mean <-
  ggplot(study3.perceived.mean.df,
         aes(x = resource.label, y = mean, fill = condition.label)) +
  scale_y_continuous(limits = common.ylims.perceived,
                     breaks = pretty(common.ylims.perceived, n = 5),
                     expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = common.ylims.perceived, clip = "off") +
  geom_bar(stat = "identity", color = cbPalette[4],
           position = position_dodge(width = 0.9), alpha = 0.5) +
  scale_fill_manual(values = c("digital" = cbPalette[2], "paper-based" = cbPalette[2]),
                    guide = "none") +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                width = 0.2, position = position_dodge(width = 0.9)) +
  geom_point(
    data = study3.perceived.mean.df,
    aes(x = resource.label, y = mean, group = condition.label),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], fill = cbPalette[4]
  ) +
  labs(x = "", y = expression(AUCi[perceived])) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold", family = "latex"),
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +
  facet_grid(. ~ condition.label, switch = "x") +
  
  # ---------- DIGITAL panel: gain vs loss ----------
  geom_segment(data = subset(study3.perceived.mean.df, condition.label == "digital"),
             aes(x = 1, xend = 2, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study3.perceived.mean.df, condition.label == "digital"),
               aes(x = 1, xend = 1, y = ymax,
                   yend = mean[resource == "gain" & condition.label == "digital"] + 
                     sd[resource == "gain" & condition.label == "digital"] + 1),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study3.perceived.mean.df, condition.label == "digital"),
               aes(x = 2, xend = 2, y = ymax,
                   yend = mean[resource == "loss" & condition.label == "digital"] +
                     sd[resource == "loss" & condition.label == "digital"] + 1),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study3.perceived.mean.df, condition.label == "digital"),
            aes(x = 1.5, y = ytext,
                label = paste0("H3b ", sigstars.study3[["h1b.perceived"]])),
            color = cbPalette[6], size = 5, family = "latex") +
  
  # ---------- PAPER-BASED panel: gain vs loss ----------
  geom_segment(data = subset(study3.perceived.mean.df, condition.label == "paper-based"),
             aes(x = 1, xend = 2, y = ymax, yend = ymax),
             color = cbPalette[6], linewidth = 0.75) +
  geom_segment(data = subset(study3.perceived.mean.df, condition.label == "paper-based"),
               aes(x = 1, xend = 1, y = ymax,
                   yend = mean[resource == "gain" & condition.label == "paper-based"] + 
                     sd[resource == "gain" & condition.label == "paper-based"] + 1),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_segment(data = subset(study3.perceived.mean.df, condition.label == "paper-based"),
               aes(x = 2, xend = 2, y = ymax,
                   yend = mean[resource == "loss" & condition.label == "paper-based"] +
                     sd[resource == "loss" & condition.label == "paper-based"] + 1),
               color = cbPalette[6], linewidth = 0.75, arrow = arrow_single) +
  geom_text(data = subset(study3.perceived.mean.df, condition.label == "paper-based"),
            aes(x = 1.5, y = ytext,
                label = paste0("H4b ", sigstars.study3[["h2b.perceived"]])),
            color = cbPalette[6], size = 5, family = "latex")

print(p.study3.perceived.mean)

############################
#
# H4: The stress increase associated with the loss of digital resources is larger than the stress increase associated with the loss of traditional resources. 
#
############################
# Cortisol
##################
study3.cortisol.delta.df <- study3.final.df %>%
  filter(resource %in% c("gain", "loss")) %>%
  select(participant.id, condition.label, resource, AUCi.cortisol) %>%
  mutate(
    condition.label = case_when(
      condition.label == "DIGITAL" ~ "digital",
      condition.label == "TRADITIONAL" ~ "paper-based"
    ))%>%
  pivot_wider(names_from = resource, values_from = AUCi.cortisol) %>%
  mutate(
    delta.loss = loss - gain
  ) %>% 
  group_by(condition.label) %>%
  reframe(
    mean.delta.loss = mean(delta.loss, na.rm = TRUE),
    std.err.delta.loss = sd(delta.loss, na.rm = TRUE) / sqrt(n()),
    sd.delta.loss = sd(delta.loss, na.rm = TRUE),
    n.delta.loss = n(),
    
    .groups = "drop"
  )

# Compute comparison bars directly from study3.cortisol.df
study3.cortisol.delta.coordinate.df <- study3.cortisol.mean.df %>%
  filter(resource %in% c("gain", "loss")) %>%
  select(condition.label, resource, mean, std.err) %>%
  pivot_wider(names_from = resource, values_from = c(mean, std.err)) %>%
  mutate(
    # Calculate difference bar positions (for gain vs loss)
    diffbar.gain.loss.xmin = 1.5, diffbar.gain.loss.xmax = 3.5,
    diffbar.gain.loss.ymin = pmin(mean_gain, mean_loss),
    diffbar.gain.loss.ymax = pmax(mean_gain, mean_loss),
    
    # Centers where the delta point/errorbar will sit
    y.center.gain.loss = (diffbar.gain.loss.ymin + diffbar.gain.loss.ymax) / 2,
    x.center.gain.loss = (diffbar.gain.loss.xmin + diffbar.gain.loss.xmax)/2
  ) %>%
  left_join(
    study3.cortisol.delta.df %>%
      select(condition.label,
             mean.delta.loss,  sd.delta.loss),
    by = "condition.label"
  )

#X mapping and labels
study3.cortisol.mean.df <- study3.cortisol.mean.df %>%
  mutate(
    x = factor(paste(resource, condition.label, sep = "_"),
               levels = c("gain_digital", "loss_digital",
                          "gain_paper-based", "loss_paper-based")),
    x.label = c("adoption", "discontinuance",
                "adoption", "discontinuance")
  )

# Plot delta
# common y limits
ymax3  <- max(study3.cortisol.delta.df$mean.delta.loss[study3.cortisol.delta.df$condition.label == "digital"] + (study3.cortisol.delta.df$sd.delta.loss[study3.cortisol.delta.df$condition.label == "paper-based"])/2, na.rm = TRUE) * 1.1
ytext3 <- max(study3.cortisol.delta.df$mean.delta.loss[study3.cortisol.delta.df$condition.label == "digital"] + (study3.cortisol.delta.df$sd.delta.loss[study3.cortisol.delta.df$condition.label == "paper-based"])/2, na.rm = TRUE) * 1

# 
p.study3.cortisol.delta <-  
  ggplot(study3.cortisol.mean.df, aes(x = x, y = mean, fill = condition.label)) +
  scale_y_continuous(limits = common.ylims.cortisol,
                     breaks = pretty(common.ylims.cortisol, n = 5),
                     expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = common.ylims.cortisol, clip = "off") +
  geom_bar(stat = "identity", 
           color = cbPalette[2], 
           position = position_dodge(width = 0.9), 
           alpha = 0.5) +
  scale_fill_manual(values = c("digital" = cbPalette[1], "paper-based" = cbPalette[1]), guide = "none") +
  
  scale_x_discrete(labels = setNames(study3.cortisol.mean.df$x.label, #Labels
                                     study3.cortisol.mean.df$x)) +
  labs(x = "", y = expression(AUCi[cortisol])) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold"), 
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +
  
  # ---------- DIGITAL panel: gain → loss ----------
 geom_rect(data = subset(study3.cortisol.delta.coordinate.df, condition.label == "digital"),
          aes(xmin = 1.25, xmax = 1.75,
              ymin = diffbar.gain.loss.ymin, ymax = diffbar.gain.loss.ymax),
          fill = cbPalette[2], color = "black", inherit.aes = FALSE) +
  geom_point(
    data = subset(study3.cortisol.delta.coordinate.df, condition.label == "digital"),
    aes(x = 1.5, y = y.center.gain.loss),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study3.cortisol.delta.coordinate.df, condition.label == "digital"),
                aes(x = 1.5,
                    ymin = y.center.gain.loss - sd.delta.loss,
                    ymax = y.center.gain.loss + sd.delta.loss),
                width = 0.1, inherit.aes = FALSE) +
  
  # ---------- TRADITIONAL panel: gain → loss ----------
 geom_rect(data = subset(study3.cortisol.delta.coordinate.df, condition.label == "paper-based"),
          aes(xmin = 3.25, xmax = 3.75,
              ymin = diffbar.gain.loss.ymin, ymax = diffbar.gain.loss.ymax),
          fill = cbPalette[2], color = "black", inherit.aes = FALSE) +
  geom_point(
    data = subset(study3.cortisol.delta.coordinate.df, condition.label == "paper-based"),
    aes(x = 3.5, y = y.center.gain.loss),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study3.cortisol.delta.coordinate.df, condition.label == "paper-based"),
                aes(x = 3.5,
                    ymin = y.center.gain.loss - sd.delta.loss,
                    ymax = y.center.gain.loss + sd.delta.loss),
                width = 0.1, inherit.aes = FALSE) +
  
  # Cross-condition annotation for H6 (loss–gain): keeps your original logic/placement
  geom_segment(aes(x = 1.5, xend = 3.5, y = ymax3, yend = ymax3),
               color = cbPalette[7], linewidth = 0.75) +
  geom_segment(data = subset(study3.cortisol.delta.coordinate.df, condition.label == "digital"),
               aes(x = 1.5, xend = 1.5, y = ymax3,
                   yend = (y.center.gain.loss+sd.delta.loss[condition.label == "digital"]+0.02)),
               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
  
  geom_segment(data = subset(study3.cortisol.delta.coordinate.df, condition.label == "paper-based"),
               aes(x = 3.5, xend = 3.5, y = ymax3,
                   yend = (y.center.gain.loss+sd.delta.loss[condition.label == "paper-based"]+0.02)),
               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
  geom_text(aes(x = 2.5, y = ytext3,
                label = paste0("H3 ", sigstars.study3$h4.cortisol)),
            color = cbPalette[7], size = 5, family = "latex") #+
  
  # Condition labels beneath panels (as you had)
  #annotate("text", x = 1.5, y = min(common.ylims.cortisol) + 0.02 * diff(range(common.ylims.cortisol)),
  #         label = "digital", size = 6, fontface = "bold", family = "latex") +
  #annotate("text", x = 3.5, y = min(common.ylims.cortisol) + 0.02 * diff(range(common.ylims.cortisol)),
   #        label = "paper-based", size = 6, fontface = "bold", family = "latex")

print(p.study3.cortisol.delta)


######################################################
study3.perceived.delta.df <- study3.final.df %>%
  filter(resource %in% c("gain", "loss")) %>%
  select(participant.id, condition.label, resource, AUCi.perceived) %>%
  mutate(
    condition.label = case_when(
      condition.label == "DIGITAL" ~ "digital",
      condition.label == "TRADITIONAL" ~ "paper-based"
    ))%>%
  pivot_wider(names_from = resource, values_from = AUCi.perceived) %>%
  mutate(
    delta.loss = loss - gain
  ) %>% 
  group_by(condition.label) %>%
  reframe(
    mean.delta.loss = mean(delta.loss, na.rm = TRUE),
    std.err.delta.loss = sd(delta.loss, na.rm = TRUE) / sqrt(n()),
    sd.delta.loss = sd(delta.loss, na.rm = TRUE),
    n.delta.loss = n(),
    
    .groups = "drop"
  )

# Compute comparison bars directly from study3.perceived.df
study3.perceived.delta.coordinate.df <- study3.perceived.mean.df %>%
  filter(resource %in% c("gain", "loss")) %>%
  select(condition.label, resource, mean, std.err) %>%
  pivot_wider(names_from = resource, values_from = c(mean, std.err)) %>%
  mutate(
    # Calculate difference bar positions (for gain vs loss)
    diffbar.gain.loss.xmin = 1.5, diffbar.gain.loss.xmax = 3.5,
    diffbar.gain.loss.ymin = pmin(mean_gain, mean_loss),
    diffbar.gain.loss.ymax = pmax(mean_gain, mean_loss),
    
    # Centers where the delta point/errorbar will sit
    y.center.gain.loss = (diffbar.gain.loss.ymin + diffbar.gain.loss.ymax) / 2,
    x.center.gain.loss = (diffbar.gain.loss.xmin + diffbar.gain.loss.xmax)/2
  ) %>%
  left_join(
    study3.perceived.delta.df %>%
      select(condition.label,
             mean.delta.loss,  sd.delta.loss),
    by = "condition.label"
  )

#X mapping and labels
study3.perceived.mean.df <- study3.perceived.mean.df %>%
  mutate(
    x = factor(paste(resource, condition.label, sep = "_"),
               levels = c("gain_digital", "loss_digital",
                          "gain_paper-based", "loss_paper-based")),
    x.label = c("adoption", "discontinuance",
                "adoption", "discontinuance")
  )

# Plot delta
# common y limits
ymax3  <- max(study3.perceived.delta.df$mean.delta.loss[study3.perceived.delta.df$condition.label == "digital"] + (study3.perceived.delta.df$sd.delta.loss[study3.perceived.delta.df$condition.label == "paper-based"])/2, na.rm = TRUE) * 1.1
ytext3 <- max(study3.perceived.delta.df$mean.delta.loss[study3.perceived.delta.df$condition.label == "digital"] + (study3.perceived.delta.df$sd.delta.loss[study3.perceived.delta.df$condition.label == "paper-based"])/2, na.rm = TRUE) * 1

# 
p.study3.perceived.delta <-  
  ggplot(study3.perceived.mean.df, aes(x = x, y = mean, fill = condition.label)) +
  scale_y_continuous(limits = common.ylims.perceived,
                     breaks = pretty(common.ylims.perceived, n = 5),
                     expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = common.ylims.perceived, clip = "off") +
  geom_bar(stat = "identity", 
           color = cbPalette[2], 
           position = position_dodge(width = 0.9), 
           alpha = 0.5) +
  scale_fill_manual(values = c("digital" = cbPalette[1], "paper-based" = cbPalette[1]), guide = "none") +
  
  scale_x_discrete(labels = setNames(study3.perceived.mean.df$x.label, #Labels
                                     study3.perceived.mean.df$x)) +
  labs(x = "", y = expression(AUCi[perceived])) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold"), 
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +
  
  # ---------- DIGITAL panel: gain → loss ----------
geom_rect(data = subset(study3.perceived.delta.coordinate.df, condition.label == "digital"),
          aes(xmin = 1.25, xmax = 1.75,
              ymin = diffbar.gain.loss.ymin, ymax = diffbar.gain.loss.ymax),
          fill = cbPalette[2], color = "black", inherit.aes = FALSE) +
  geom_point(
    data = subset(study3.perceived.delta.coordinate.df, condition.label == "digital"),
    aes(x = 1.5, y = y.center.gain.loss),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study3.perceived.delta.coordinate.df, condition.label == "digital"),
                aes(x = 1.5,
                    ymin = y.center.gain.loss - sd.delta.loss,
                    ymax = y.center.gain.loss + sd.delta.loss),
                width = 0.1, inherit.aes = FALSE) +
  
  # ---------- TRADITIONAL panel: gain → loss ----------
geom_rect(data = subset(study3.perceived.delta.coordinate.df, condition.label == "paper-based"),
          aes(xmin = 3.25, xmax = 3.75,
              ymin = diffbar.gain.loss.ymin, ymax = diffbar.gain.loss.ymax),
          fill = cbPalette[2], color = "black", inherit.aes = FALSE) +
  geom_point(
    data = subset(study3.perceived.delta.coordinate.df, condition.label == "paper-based"),
    aes(x = 3.5, y = y.center.gain.loss),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], fill = cbPalette[4]
  ) +
  geom_errorbar(data = subset(study3.perceived.delta.coordinate.df, condition.label == "paper-based"),
                aes(x = 3.5,
                    ymin = y.center.gain.loss - sd.delta.loss,
                    ymax = y.center.gain.loss + sd.delta.loss),
                width = 0.1, inherit.aes = FALSE) +
  
  # Cross-condition annotation for H6 (loss–gain): keeps your original logic/placement
  geom_segment(aes(x = 1.5, xend = 3.5, y = ymax3, yend = ymax3),
               color = cbPalette[7], linewidth = 0.75, inherit.aes = FALSE) +
  geom_segment(data = subset(study3.perceived.delta.coordinate.df, condition.label == "digital"),
               aes(x = 1.5, xend = 1.5, y = ymax3,
                   yend = (y.center.gain.loss+sd.delta.loss[condition.label == "digital"]+1)),
               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
  
  geom_segment(data = subset(study3.perceived.delta.coordinate.df, condition.label == "paper-based"),
               aes(x = 3.5, xend = 3.5, y = ymax3,
                   yend = (y.center.gain.loss+sd.delta.loss[condition.label == "paper-based"]+1)),
               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single, inherit.aes = FALSE) +
  geom_text(aes(x = 2.5, y = ytext3,
                label = paste0("H3 ", sigstars.study3$h4.perceived)),
            color = cbPalette[7], size = 5, family = "latex", inherit.aes = FALSE) #+
  
  # Condition labels beneath panels (as you had)
  #annotate("text", x = 1.5, y = min(common.ylims.perceived) + 0.05 * diff(range(common.ylims.perceived)),
  #         label = "digital", size = 6, fontface = "bold", family = "latex") +
  #annotate("text", x = 3.5, y = min(common.ylims.perceived) + 0.05 * diff(range(common.ylims.perceived)),
  #         label = "paper-based", size = 6, fontface = "bold", family = "latex")

print(p.study3.perceived.delta)

# Save the plot to a PDF file
ggsave(file.path(artwork.dir, "p.study3.cortisol.mean.pdf"), plot = p.study3.cortisol.mean, width = 20, height = 20, units = "cm") 
ggsave(file.path(artwork.dir, "p.study3.perceived.mean.pdf"), plot = p.study3.perceived.mean, width = 20, height = 20, units = "cm")
ggsave(file.path(artwork.dir, "p.study3.cortisol.delta.pdf"), plot = p.study3.cortisol.delta, width = 20, height = 20, units = "cm") 
ggsave(file.path(artwork.dir, "p.study3.perceived.delta.pdf"), plot = p.study3.perceived.delta, width = 20, height = 20, units = "cm")

remove(study3.cortisol.delta.df, study3.perceived.delta.df, study3.cortisol.delta.coordinate.df, study3.perceived.delta.coordinate.df) # clean workspace

################################
#
#'@section    STUDY 4
#
################################

# Apply to whole list
sigstars.study4 <- lapply(pvals.study4, get.significance.stars)

# Cortisol
study4.cortisol.mean.df <- study4.final.df %>%
  filter(resource %in% c("digital", "traditional")) %>%
  group_by(resource) %>%
  reframe(
    mean = mean(AUCi.cortisol, na.rm = TRUE),
    std.err = sd(AUCi.cortisol, na.rm = TRUE) / sqrt(n()),
    sd = sd(AUCi.cortisol, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>% 
  mutate(
    x = factor(paste(resource),
               levels = c("digital", "traditional")),
    x.label = c("\ndigital", "\npaper-based"),  # 2 in total
    condition.label = c("digital", "paper-based")
  )

combined.cortisol.df <- bind_rows(study4.cortisol.mean.df, study3.cortisol.mean.df)%>%
  dplyr::filter(!(x %in% c("gain_paper-based", "loss_paper-based"))) %>%
  dplyr::mutate(
    x = factor(x, levels = c("gain_digital", "loss_digital", "digital", "traditional"))
  ) %>%
  dplyr::arrange(x)

# Plot mean
p.study4.study3.cortisol <-  
  ggplot(combined.cortisol.df, aes(x = x, y = mean, fill = condition.label)) +
  
  geom_bar(stat = "identity", color = cbPalette[4], 
           position = position_dodge(width = 0.9), alpha = 0.5) +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                width = 0.2, position = position_dodge(width = 0.9)) +
  geom_point(
    aes(x = x, y = mean, group = condition.label),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], fill = cbPalette[4]
  ) +
  scale_fill_manual(values = c("digital" = cbPalette[2], "paper-based" = cbPalette[2]), guide = "none") +
  scale_x_discrete(labels = setNames(combined.cortisol.df$x.label, #Labels
                                     combined.cortisol.df$x)) +
  labs(x = "", y = expression(AUCi[cortisol])) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold"), 
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +
  
  # ---------- STUDY 3: digital (adoption → discontinuance) ----------
  annotate("segment", x = 1, xend = 1.95, y = 0.17, yend = 0.17,
         color = cbPalette[7], linewidth = 0.75) +
  annotate("segment", x = 1, xend = 1, y = 0.17, yend = with(subset(combined.cortisol.df, x == "gain_digital"), mean + sd + 0.02),
           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("segment", x = 1.95, xend = 1.95, y = 0.17, yend = with(subset(combined.cortisol.df, x == "loss_digital"), mean + sd + 0.02),
           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("text", x = 1.475, y = 0.14,
           label = paste0("H3b ", sigstars.study3$h1b.cortisol),
           color = cbPalette[7], size = 5, family = "latex") +
  
    # ---------- STUDY 4: digital → paper-based ----------
  annotate("segment", x = 3, xend = 3.95, y = 0.17, yend = 0.17,
               color = cbPalette[7], linewidth = 0.75) +
  annotate("segment", x = 3, xend = 3, y = 0.17, yend = with(subset(combined.cortisol.df, x == "digital"), mean + sd + 0.02),
               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("segment", x = 3.95, xend = 3.95, y = 0.17, yend = with(subset(combined.cortisol.df, x == "traditional"), mean + sd + 0.02),
               color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("text", x = 3.475, y = 0.14,
                label = paste0("H7 ", sigstars.study4$cortisol),
            color = cbPalette[7], size = 5, family = "latex") +
  
  # ---------- STUDY 3: paper-based (adoption → discontinuance) ----------
#  annotate("segment", x = 5, xend = 6, y = 0.014, yend = 0.014,
#           color = cbPalette[7], linewidth = 0.75) +
#  annotate("segment", x = 5, xend = 5, y = 0.014, yend = combined.cortisol.df$mean[combined.cortisol.df$x== "gain_TRADITIONAL"],
#           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
#  annotate("segment", x = 6, xend = 6, y = 0.014, yend = combined.cortisol.df$mean[combined.cortisol.df$x == "loss_TRADITIONAL"],
#           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
#  annotate("text", x = 5.5, y = 0.02,
#           label = paste0(sigstars.study3$h2b.cortisol),
#           color = cbPalette[7], size = 5, family = "latex") +
  
  # ---------- CROSS COMPARISON: study 4 (paper-based) → study 3 (digital discontinuance) ----------
  annotate("segment", x = 2.05, xend = 4.05, y = 0.2, yend = 0.2,
           color = cbPalette[7], linewidth = 0.75) +
  annotate("segment", x = 2.05, xend = 2.05, y = 0.2, yend = with(subset(combined.cortisol.df, x == "loss_digital"), mean + sd + 0.02),
           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("segment", x = 4.05, xend = 4.05, y = 0.2, yend = with(subset(combined.cortisol.df, x == "traditional"), mean + sd + 0.02),
           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("text", x = 3, y = 0.22,
           label = paste0(sigstars.study4$traditionalvslossdigital.cortisol),
           color = cbPalette[7], size = 5, family = "latex")

print(p.study4.study3.cortisol)

# perceived
study4.perceived.mean.df <- study4.final.df %>%
  filter(resource %in% c("digital", "traditional")) %>%
  group_by(resource) %>%
  reframe(
    mean = mean(AUCi.perceived, na.rm = TRUE),
    std.err = sd(AUCi.perceived, na.rm = TRUE) / sqrt(n()),
    sd = sd(AUCi.perceived, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>% 
  mutate(
    x = factor(paste(resource),
               levels = c("digital", "traditional")),
    x.label = c("\ndigital", "\npaper-based"),  # 2 in total
    condition.label = c("digital", "paper-based")
  )

study3.perceived.mean.df <- study3.perceived.mean.df %>%
  mutate(
    x = factor(paste(resource, condition.label, sep = "_"),
               levels = c("gain_digital", "loss_digital",
                          "gain_paper-based", "loss_paper-based")),
    x.label = c("adoption", "discontinuance", "adoption", "discontinuance")
  )

combined.perceived.df <- bind_rows(study4.perceived.mean.df, study3.perceived.mean.df)%>%
  dplyr::filter(!(x %in% c("gain_paper-based", "loss_paper-based")))%>%
  dplyr::mutate(
    x = factor(x, levels = c("gain_digital", "loss_digital", "digital", "traditional"))
  ) %>%
  dplyr::arrange(x)

# Plot mean
p.study4.study3.perceived <-  
  ggplot(combined.perceived.df, aes(x = x, y = mean, fill = condition.label)) +
  
  geom_bar(stat = "identity", color = cbPalette[4], 
           position = position_dodge(width = 0.9), alpha = 0.5) +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                width = 0.2, position = position_dodge(width = 0.9)) +
  geom_point(
    aes(x = x, y = mean, group = condition.label),
    position = position_dodge(width = 0.9),
    shape = 21, size = 2, color = cbPalette[4], fill = cbPalette[4]
  ) +
  scale_fill_manual(values = c("digital" = cbPalette[2], "paper-based" = cbPalette[2]), guide = "none") +
  scale_x_discrete(labels = setNames(combined.perceived.df$x.label, #Labels
                                     combined.perceived.df$x)) +
  labs(x = "", y = expression(AUCi[perceived])) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        strip.background = element_blank(),
        strip.placement = "outside",
        strip.text.x = element_text(size = 20, face = "bold"), 
        axis.line = element_line(colour = "black"),
        plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
        text = element_text(size = 24, family = "latex")) +
  
  # ---------- STUDY 3: digital (adoption → discontinuance) ----------
  annotate("segment", x = 1, xend = 1.95, y = 14, yend = 14,
         color = cbPalette[7], linewidth = 0.75) +
  annotate("segment", x = 1, xend = 1, y = 14, yend = with(subset(combined.perceived.df, x == "gain_digital"), mean + sd + 0.5),
           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("segment", x = 1.95, xend = 1.95, y = 14, yend = with(subset(combined.perceived.df, x == "loss_digital"), mean + sd + 0.5),
           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("text", x = 1.475, y = 12.5,
           label = paste0("H3b ", sigstars.study3$h1b.perceived),
           color = cbPalette[7], size = 5, family = "latex") +
  
  # ---------- STUDY 4: digital → paper-based ----------
  annotate("segment", x = 3, xend = 3.95, y = 15, yend = 15,
           color = cbPalette[7], linewidth = 0.75) +
  annotate("segment", x = 3, xend = 3, y = 15, yend = with(subset(combined.perceived.df, x == "digital"), mean + sd + 0.5),
           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("segment", x = 3.95, xend = 3.95, y = 15, yend = with(subset(combined.perceived.df, x == "traditional"), mean + sd + 0.5),
           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("text", x = 3.475, y = 13.5,
           label = paste0("H7 ", sigstars.study4$perceived),
           color = cbPalette[7], size = 5, family = "latex") +

  
  # ---------- STUDY 3: paper-based (adoption → discontinuance) ----------
#  annotate("segment", x = 5, xend = 6, y = 6, yend = 6,
#           color = cbPalette[7], linewidth = 0.75) +
#  annotate("segment", x = 5, xend = 5, y = 6, yend = combined.perceived.df$mean[combined.perceived.df$resource == "gain" & combined.perceived.df$condition.label == "TRADITIONAL"],
#           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
#  annotate("segment", x = 6, xend = 6, y = 6, yend = combined.perceived.df$mean[combined.perceived.df$resource == "loss" & combined.perceived.df$condition.label == "TRADITIONAL"],
#           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
#  annotate("text", x = 5.5, y = 6.5,
#           label = paste0(sigstars.study3$h2b.perceived),
#           color = cbPalette[7], size = 5, family = "latex") +
  
  # ---------- CROSS COMPARISON: study 4 (paper-based) → study 3 (digital discontinuance) ----------
  annotate("segment", x = 2.05, xend = 4.05, y = 16, yend = 16,
           color = cbPalette[7], linewidth = 0.75) +
  annotate("segment", x = 2.05, xend = 2.05, y = 16, yend = with(subset(combined.perceived.df, x == "loss_digital"), mean + sd + 0.5),
           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("segment", x = 4.05, xend = 4.05, y = 16, yend = with(subset(combined.perceived.df, x == "traditional"), mean + sd + 0.5),
           color = cbPalette[7], linewidth = 0.75, arrow = arrow_single) +
  annotate("text", x = 3, y = 17.5,
           label = paste0(sigstars.study4$traditionalvslossdigital.perceived),
           color = cbPalette[7], size = 5, family = "latex")

print(p.study4.study3.perceived)

ggsave(file.path(artwork.dir, "p.study4.study3.cortisol.pdf"), plot = p.study4.study3.cortisol, width = 20, height = 20, units = "cm") 
ggsave(file.path(artwork.dir, "p.study4.study3.perceived.pdf"), plot = p.study4.study3.perceived, width = 20, height = 20, units = "cm")
