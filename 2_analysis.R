#---- Transitions from cohabitation to kid ----

#---- Load the necessary libraries and functions ----

library(data.table)
library(TwoTimeScales)
library(Hmisc)

# ---- Load the data ----
load("Data/data_cleaned_with_covariates.Rda")

# ---- Analysis ----
du <- ds <- .5 # half-year

range(data_covs$agecohab)
range(data_covs$duration_y)
range(data_covs$duration_entry_y)

data2d <- prepare_data(data = data_covs,
  u = "agecohab",
  s_in = "duration_entry_y",
  s_out = "duration_y",
  events = "kid",
  ds = ds,
  du = du,
  min_u = 18, max_u = 50,
  min_s = 0, max_s = 31.5
)

print(data2d)

model_no_cov <- fit2ts(data2d,
                       Bbases_spec = list(
                         nseg_u = 13,
                         nseg_s = 13,
                         min_u = 18, max_u = 50,
                         min_s = 0, max_s = 31.5
                       ))

summary(model_no_cov)

par(cex.main = 2, font.main = 1, cex.lab = 1.5)
plot(model_no_cov,
     plot_options = list(
       xlab = "Age at cohabitation",
       ylab = "Duration of the cohabitation",
       main = "Hazard of first birth"
     ))

# ---- with covariates ----
describe(data_covs$isced)
data_covs <- data_covs[isced != -7]
data_covs[, education := ifelse(isced %in% c(0:3), "school/lower", NA)]
data_covs[, education := ifelse(isced %in% c(4:6), "middle", education)]
data_covs[, education := ifelse(isced %in% c(7:8), "high", education)]

describe(data_covs$pisced)
data_covs <- data_covs[pisced != -7]
data_covs[, peducation := ifelse(pisced %in% c(0:3), "school/lower", NA)]
data_covs[, peducation := ifelse(pisced %in% c(4:6), "middle", peducation)]
data_covs[, peducation := ifelse(pisced %in% c(7:8), "high", peducation)]

#save(data_covs, file = "Data/data_cleaned_with_covariates.Rda")

# Separate analysis by gender of the anchor -----
men <- data_covs[sex == 1]
women <- data_covs[sex == 2]
range(men$agecohab)
range(men$duration_entry_y)
range(men$duration_y)

range(women$agecohab)
range(women$duration_entry_y)
range(women$duration_y)

# Without covariates at first
data2d_men_nocovs <- prepare_data(data = men,
                                  u = "agecohab",
                                  s_in = "duration_entry_y",
                                  s_out = "duration_y",
                                  events = "kid",
                                  ds = ds,
                                  du = du,
                                  min_u = 18, max_u = 49.5,
                                  min_s = 0, max_s = 28.5)
print(data2d_men_nocovs)

data2d_women_nocovs <- prepare_data(data = women,
                                    u = "agecohab",
                                    s_in = "duration_entry_y",
                                    s_out = "duration_y",
                                    events = "kid",
                                    ds = ds,
                                    du = du,
                                    min_u = 18, max_u = 49.5,
                                    min_s = 0, max_s = 31.5)

print(data2d_women_nocovs)

# Analysis by gender and without covariates 
mod_men_nocov <- fit2ts(data2d_men_nocovs,
                       Bbases_spec = list(
                         nseg_u = 13,
                         nseg_s = 11,
                         min_u = 18, max_u = 49.5,
                         min_s = 0, max_s = 28.5
                       ))

summary(mod_men_nocov)

mod_women_nocov <- fit2ts(data2d_women_nocovs,
                        Bbases_spec = list(
                          nseg_u = 13,
                          nseg_s = 13,
                          min_u = 18, max_u = 49.5,
                          min_s = 0, max_s = 31.5
                        ))

summary(mod_women_nocov)

breaks <- seq(0, 0.45, length = 51)
par(cex.main = 2, font.main = 1, cex.lab = 1.5,
    mfrow = c(1,2))
plot(mod_men_nocov,
     plot_options = list(
       breaks = breaks,
       xlab = "Age at cohabitation",
       ylab = "Duration of the cohabitation",
       main = "Hazard of first birth - Men"
     ))

plot(mod_women_nocov,
     plot_options = list(
       breaks = breaks,
       xlab = "Age at cohabitation",
       ylab = "Duration of the cohabitation",
       main = "Hazard of first birth - Women"
     ))


# Now controlling for education 
datawom2ts <- prepare_data(data = women,
                           u = "agecohab",
                           s_in = "duration_entry_y",
                           s_out = "duration_y",
                           events = "kid",
                           ds = .5,                   # half-year
                           du = .5,
                           covs = "education",
                           individual = TRUE)

mod_wom_education <- fit2ts(datawom2ts,
                        Bbases_spec = list(
                          nseg_u = 10,
                          nseg_s = 10,
                          min_u = 18, max_u = 48.5,
                          min_s = 0, max_s = 31.5
                        ),
                        lrho = c(0.2,0.2))


datamen2ts <- prepare_data(data = men,
                           u = "agecohab",
                           s_in = "duration_entry_y",
                           s_out = "duration_y",
                           events = "kid",
                           ds = .5,                   # half-year
                           du = .5,
                           covs = "education",
                           individual = TRUE)

mod_men_education <- fit2ts(datamen2ts,
                            Bbases_spec = list(
                              nseg_u = 10,
                              nseg_s = 10,
                              min_u = 18, max_u = 48.5,
                              min_s = 0, max_s = 28.5
                            ),
                            lrho = c(0.2,0.2))


# ---- Predict hazards ----

newdata1 <- expand.grid("agecohab" = c(20, 30, 35),
                        "duration_y" = seq(0, 30, by = .2),
                        "education_middle" = 1,
                        "education_high" = 0)
newdata1$attainedage <- newdata1$agecohab + newdata1$duration_y
newdata1 <- subset(newdata1, attainedage <= 50)

newdata2 <- expand.grid("agecohab" = c(20, 30, 35),
                        "duration_y" = seq(0, 30, by = .2),
                        "education_middle" = 0,
                        "education_high" = 0)
newdata2$attainedage <- newdata2$agecohab + newdata2$duration_y
newdata2 <- subset(newdata2, attainedage <= 50)

predicted_haz1 <- predict(mod_wom_education,
                          newdata = newdata1,
                          u = "agecohab",
                          s = "duration_y",
                          z = c("education_middle",
                                "education_high"))

predicted_haz2 <- predict(mod_wom_education,
                          newdata = newdata2,
                          u = "agecohab",
                          s = "duration_y",
                          z = c("education_middle",
                                "education_high"))

par(font.main = 1,
    cex.main = 1.8, cex.lab = 1.2,
    mar = c(5, 4, 4, 1),
    oma = c(0, 0, 0, 0)+.2)
plot(1,1, type = "n",
     xlim = c(0, 30),
     ylim = c(0, max(predicted_haz1$hazard)),
     main = "Predicted hazard",
     xlab = "Duration of the cohabitation",
     ylab = "Hazard"
)
with(subset(predicted_haz1, agecohab == 20), 
     lines(duration_y, hazard,
           lwd = 2,
           lty = 1, 
           col = viridis(3)[3]))
with(subset(predicted_haz1, agecohab == 30), 
     lines(duration_y, hazard,
           lwd = 2,
           lty = 1, 
           col = viridis(3)[2]))
with(subset(predicted_haz1, agecohab == 35), 
     lines(duration_y, hazard,
           lwd = 2,
           lty = 1, 
           col = viridis(3)[1]))

with(subset(predicted_haz2, agecohab == 20), 
     lines(duration_y, hazard,
           lwd = 2,
           lty = 2, 
           col = viridis(3)[3]))
with(subset(predicted_haz2, agecohab == 30), 
     lines(duration_y, hazard,
           lwd = 2,
           lty = 2, 
           col = viridis(3)[2]))
with(subset(predicted_haz2, agecohab == 35), 
     lines(duration_y, hazard,
           lwd = 2,
           lty = 2, 
           col = viridis(3)[1]))
legend(20, .2, 
       cex = 1.2,
       legend = c(20,30,35),
       title = "Age at entry into cohabitation",
       lwd = 2,
       bty = "n",
       col = rev(viridis(3)))
legend(22, .12, 
       cex = 1.2,
       legend = c("Low", "Middle"),
       title = "Education",
       lwd = 2,
       lty = 1:2,
       bty = "n")


