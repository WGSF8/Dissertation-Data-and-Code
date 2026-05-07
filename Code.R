install.packages("readxl")
library(readxl)
setwd("~/Desktop")
data <- read_excel("Data.xlsx")

data$FDI_stockm <- data$FDI_in_stock * 1000000 #converting FDI stock to USD
data$FDI_pct <- (data$FDI_stockm / data$GDP) * 100 #transforming outcome variable to be % of GDP

#creating and cleaning 2 data sets:
#1st with EoDB, 2nd without EoDB for greater data points
d1_pct_eodb <- data[, c("country", "year", "FDI_pct",
                       "rents", "WGI_CC", "polity", "trade_open", "tax", "BIT", "IPRI", "EoDB")]
d1_pct_eodb <- d1_pct_eodb[complete.cases(d1_pct_eodb), ]

d2_pct <- data[, c("country", "year", "FDI_pct",
                   "rents", "WGI_CC", "polity", "trade_open", "tax", "BIT", "IPRI")]
d2_pct <- d2_pct[complete.cases(d2_pct), ] 


install.packages("ggplot2")
library(ggplot2)
install.packages("interactions") 
library(interactions) 
install.packages("stargazer")
library(stargazer) #OpenAI (2026) used to create tables using this package. 


stepd1a <- lm(FDI_pct ~ rents, data = d1_pct_eodb)
stepd1b <- lm(FDI_pct ~ rents + WGI_CC, data = d1_pct_eodb)
stepd1c <- lm(FDI_pct ~ rents + WGI_CC + polity, data = d1_pct_eodb)
stepd1d <- lm(FDI_pct ~ rents + WGI_CC + polity + trade_open, data = d1_pct_eodb)
stepd1e <- lm(FDI_pct ~ rents + WGI_CC + polity + trade_open + tax, data = d1_pct_eodb)
stepd1f <- lm(FDI_pct ~ rents + WGI_CC + polity + trade_open + tax + BIT,
              data = d1_pct_eodb)
stepd1g <- lm(FDI_pct ~ rents + WGI_CC + polity + trade_open + tax + BIT + IPRI,
              data = d1_pct_eodb)
stepd1h <- lm(FDI_pct ~ rents + WGI_CC + polity + trade_open + tax + BIT + IPRI + EoDB,
              data = d1_pct_eodb)

anova(stepd1a, stepd1b, stepd1c, stepd1d) #environmental factors block
anova(stepd1d, stepd1e, stepd1f, stepd1g, stepd1h) #strategy outcomes added beyond the environmental baseline  
anova(stepd1d, stepd1h) #testing if all strategy variables together add explanatory power beyond that of environmental variables


stepd2a <- lm(FDI_pct ~ rents,
              data = d2_pct)
stepd2b <- lm(FDI_pct ~ rents + WGI_CC, data = d2_pct)
stepd2c <- lm(FDI_pct ~ rents + WGI_CC + polity, data = d2_pct)
stepd2d <- lm(FDI_pct ~ rents + WGI_CC + polity + trade_open, data = d2_pct)
stepd2e <- lm(FDI_pct ~ rents + WGI_CC + polity + trade_open + tax, data = d2_pct)
stepd2f <- lm(FDI_pct ~ rents + WGI_CC + polity + trade_open + tax + BIT, data = d2_pct)
stepd2g <- lm(FDI_pct ~ rents + WGI_CC + polity + trade_open + tax + BIT + IPRI,
              data = d2_pct)

anova(stepd2a, stepd2b, stepd2c, stepd2d) #environmental factors block
anova(stepd2d, stepd2e, stepd2f, stepd2g) #strategy outcomes added beyond the environmental baseline   
anova(stepd2d, stepd2g) #testing if all strategy variables together add explanatory power beyond that of environmental variables


r2_pct_models <- data.frame(
  step = c(1:8, 1:7),
  
  variable_added = c("rents", "+ WGI_CC", "+ polity", "+ trade_open",
                     "+ tax", "+ BIT", "+ IPRI", "+ EoDB",
                     "rents", "+ WGI_CC", "+ polity", "+ trade_open",
                     "+ tax", "+ BIT", "+ IPRI"),
  
  specification = c(rep("FDI % GDP with EoDB", 8),
                    rep("FDI % GDP without EoDB", 7)),
  adj_r_squared = c(
    summary(stepd1a)$adj.r.squared,
    summary(stepd1b)$adj.r.squared,
    summary(stepd1c)$adj.r.squared,
    summary(stepd1d)$adj.r.squared,
    summary(stepd1e)$adj.r.squared,
    summary(stepd1f)$adj.r.squared,
    summary(stepd1g)$adj.r.squared,
    summary(stepd1h)$adj.r.squared,
    
    summary(stepd2a)$adj.r.squared,
    summary(stepd2b)$adj.r.squared,
    summary(stepd2c)$adj.r.squared,
    summary(stepd2d)$adj.r.squared,
    summary(stepd2e)$adj.r.squared,
    summary(stepd2f)$adj.r.squared,
    summary(stepd2g)$adj.r.squared))

r2_h1 <- data.frame(
  step = 1:7,
  variable_added = c("rents", "+ WGI_CC", "+ polity", "+ trade_open",
                     "+ tax", "+ BIT", "+ IPRI"),
  adj_r_squared = c(
    summary(stepd2a)$adj.r.squared,
    summary(stepd2b)$adj.r.squared,
    summary(stepd2c)$adj.r.squared,
    summary(stepd2d)$adj.r.squared,
    summary(stepd2e)$adj.r.squared,
    summary(stepd2f)$adj.r.squared,
    summary(stepd2g)$adj.r.squared))
ggplot(r2_h1, aes(x = step, y = adj_r_squared)) +
  geom_line(linewidth = 1, color = "blue") + geom_point(size = 2, color="blue") +
  geom_vline(xintercept = 4.5, linetype = "dashed") +
  annotate("text", x = 2.5, y = max(r2_h1$adj_r_squared) + 0.015,
           label = "Environmental variables", size = 3.5) +
  annotate("text", x = 6, y = max(r2_h1$adj_r_squared) + 0.015,
           label = "Strategy variables", size = 3) +
  scale_x_continuous(
    breaks = r2_h1$step,
    labels = r2_h1$variable_added) +labs(
    x = "Stepwise model speciication",
    y = "Adjusted R-squared") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
#stepwise graph showing how much variation each added variable explains
#OpenAI (2026) used to refine graph formatting and label axes titles

cor(d1_pct_eodb[, c("EoDB", "rents", "WGI_CC", "polity", 
                   "trade_open", "tax", "BIT", "IPRI")],
    use = "complete.obs")


summary(stepd1h) #baseline model with EoDB
summary(stepd2g) #baseline model without EoDB
stargazer(stepd1h, stepd2g,
          type = "text",
          column.labels = c("With EDI", "Without EoDB"),
          dep.var.labels = "FDI stock (% GDP)",
          omit.stat = c("f", "ser"))
#from now on all models exclude EoDB because it adds no statistically signficant explanatory power


int_rents <- lm(FDI_pct ~ tax*rents + BIT*rents + IPRI*rents + WGI_CC + polity + trade_open,
                data = d2_pct)
summary(int_rents)

int_WGI <- lm(FDI_pct ~ tax*WGI_CC + BIT*WGI_CC + IPRI*WGI_CC + rents + polity + trade_open,
              data = d2_pct)
summary(int_WGI)

int_polity <- lm(FDI_pct ~ tax*polity + BIT*polity + IPRI*polity + rents + WGI_CC + trade_open,
                 data = d2_pct)
summary(int_polity)

int_trade <- lm(FDI_pct ~ tax*trade_open + BIT*trade_open + IPRI*trade_open + rents + WGI_CC + polity,
                data = d2_pct)
summary(int_trade)

no_int <- stepd2g
summary(no_int)

anova(no_int, int_rents)
anova(no_int, int_WGI)
anova(no_int, int_polity)
anova(no_int, int_trade)

#summary table comparing adjusted r-squared of baseline model with interaction model
get_anova_p <- function(model) {
  anova(no_int, model)$`Pr(>F)`[2]} #cite Chatgpt and cite for whole table
interaction_r2 <- data.frame(
  model = c("Baseline",
            "Strategy x rents",
            "Strategy x WGI_CC",
            "Strategy x polity",
            "Strategy x trade_open"),
  adj_r_squared = c(summary(no_int)$adj.r.squared,
                    summary(int_rents)$adj.r.squared,
                    summary(int_WGI)$adj.r.squared,
                    summary(int_polity)$adj.r.squared,
                    summary(int_trade)$adj.r.squared),
  anova_p_value = c(NA,
                    get_anova_p(int_rents),
                    get_anova_p(int_WGI),
                    get_anova_p(int_polity),
                    get_anova_p(int_trade)))
interaction_r2$adj_r_squared <- round(interaction_r2$adj_r_squared, 3)
interaction_r2$anova_p_value <- round(interaction_r2$anova_p_value, 6)
interaction_r2

#main interaction model table
stargazer(no_int, int_trade,
          type = "text",
          column.labels = c("Baseline model",
                            "Trade openness interaction model"),
          dep.var.labels = "FDI stock (% GDP)",
          omit.stat = c("f", "ser"))

interact_plot(int_trade, pred = BIT, modx = trade_open,
  plot.points = TRUE,
  interval = TRUE,
  vary.lty = TRUE,
  legend.main = "Trade Openness Level",
  modx.labels = c("-1 SD",
                  "Mean",
                  "+1 SD"),
  x.label = "Number of BITs in force",
  y.label = "Predicted inward FDI stock (% GDP)") +
  scale_linetype_manual(
    values = c(
      "-1 SD" = "dashed",
      "Mean" = "solid",
      "+1 SD" = "dashed")) +
  guides(
    colour = guide_legend(
      title = "Trade openness level",
      override.aes = list(
        linetype = c("dashed", "solid", "dashed"),
        linewidth = c(1, 1.4, 1))), linetype = "none", fill = "none")

interact_plot(int_trade, pred = tax, modx = trade_open,
  plot.points = TRUE,
  interval = TRUE,
  vary.lty = TRUE,
  legend.main = "Trade openness level",
  modx.labels = c("-1 SD",
                  "Mean",
                  "+1 SD"),
  x.label = "Total tax and contribution rate (% of commercial profits)",
  y.label = "Predicted inward FDI stock (% GDP)") +
  scale_linetype_manual(
    values = c(
      "-1 SD" = "dashed",
      "Mean" = "solid",
      "+1 SD" = "dashed")) +
  guides(
    colour = guide_legend(
      title = "Trade openness level",
      override.aes = list(
        linetype = c("dashed", "solid", "dashed"),
        linewidth = c(1, 1.4, 1))),
    linetype = "none",
    fill = "none")  

interact_plot(int_trade, pred = IPRI, modx = trade_open,
  plot.points = TRUE,
  interval = TRUE,
  vary.lty = TRUE,
  legend.main = "Trade openness level",
  modx.labels = c("-1 SD", "Mean", "+1 SD"),
  x.label = "International property rights index",
  y.label = "Predicted inward FDI stock (% GDP)") +
  scale_linetype_manual(
    values = c("-1 SD" = "dashed",
      "Mean" = "solid",
      "+1 SD" = "dashed")) +
  guides(
    colour = guide_legend(
      title = "Trade openness level",
      override.aes = list(
        linetype = c("dashed", "solid", "dashed"),
        linewidth = c(1, 1.4, 1))),
    linetype = "none",
    fill = "none")
#OpenAI (2026) used to rename legend and axes titles


twfe_base <- lm(FDI_pct ~ rents + WGI_CC + polity + trade_open + tax + BIT + IPRI +
                  factor(country) + factor(year), data = d2_pct)
summary(twfe_base)

#strongest interaction between trade_open and strategy variables is tested through a TWFE robustness check
twfe_int_trade <- lm(FDI_pct ~ tax * trade_open + BIT * trade_open + IPRI * trade_open +
                       rents + WGI_CC + polity + factor(country) + factor(year), data = d2_pct)
summary(twfe_int_trade)

anova(twfe_base, twfe_int_trade)
stargazer(twfe_base, twfe_int_trade,
          type = "text",
          column.labels = c("TWFE baseline",
                            "TWFE trade interaction"),
          dep.var.labels = "FDI stock (% GDP)",
          omit = c("factor\\(country\\)", "factor\\(year\\)"),
          omit.stat = c("f", "ser"))

