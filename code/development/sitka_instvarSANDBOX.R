## SET WORKING DIR & PACKAGES
library(here)
library(MARSS)
library(panelr)
library(readxl)
library(tidyverse)

# set loc
here::i_am("code/development/sitka_instvarSANDBOX.R")
options(max.print=2000)

# pull in data
SJHamp.df <- read_csv(here("data", "raw", "sjh_releases.csv"), col_names = TRUE)
SJHdfg.df <- read_excel(here("data", "raw", "SJHpinkdata.xlsx"), col_names = TRUE)

# manip amp data
SJHamp.df$releases <- SJHamp.df$`Number Released`
SJHamp.df$fwSurv <- (SJHamp.df$`Freshwater Survival %`/100)
SJHamp.df$ocSurv <- (SJHamp.df$`Ocean Survival %`/100)

SJHamp.df <- SJHamp.df[-c(4, 7, 8)]

SJHamp.df$test_RO <- SJHamp.df$releases*SJHamp.df$ocSurv
SJHamp.df$test_RFO <- SJHamp.df$releases*SJHamp.df$ocSurv*SJHamp.df$fwSurv

SJHamp.df$RETURN_YEAR <- SJHamp.df$`Brood Year` + 2

# dfg releases
SJHdfgRETURNS.df <- SJHdfg.df[-c(1, 2, 4:26)]
SJHdfgRETURNS.df$returns <- SJHdfgRETURNS.df$`Total return`
SJHdfgRETURNS.df <- SJHdfgRETURNS.df[-c(2)]
SJHdfgRETURNS.df$RETURN_YEAR <- as.numeric(SJHdfgRETURNS.df$RETURN_YEAR) 

SJHamp.df <- left_join(SJHamp.df, SJHdfgRETURNS.df, by = "RETURN_YEAR")

# check correlation b/w test estimates and DFG returns
SJHampCORTEST.df <- na.omit(SJHamp.df)
cor(SJHampCORTEST.df$returns, SJHampCORTEST.df$test_RO)
  # 0.96978
cor(SJHampCORTEST.df$returns, SJHampCORTEST.df$test_RFO)
  # 0.95467
  # so RO seems good...

# cost recovery stray rates where available
# read in data
strays <- read_csv(here("data", "raw", "strayrates_raw.csv"), col_names = TRUE)

# cost recovery 
straysSJ <- strays %>% filter(Source!="ESCAPEMENT SURVEY")
straysSJ <- straysSJ %>% filter(`Stat Week` < 42)
  # dismiss real late samples (past mid-october)
straysCRw <- straysSJ %>% filter(Source=="COST RECOVERY")

# collapse around year
straysCR <- straysCRw %>%
  group_by(Year) %>%
  summarize(Marked = sum(Marked), `Not Marked` = sum(`Not Marked`))

# build total and pct, cost recovery
straysCR$CR_total = straysCR$Marked + straysCR$`Not Marked`
straysCR <- straysCR %>% filter(CR_total>=30)
  # dismiss sampling efforts w/ fewer than 30 observaitons
straysCR$SJHcr_pct = straysCR$Marked/straysCR$CR_total

straysCR$RETURN_YEAR <- straysCR$Year
straysCR <- straysCR[-c(1:4)]

# merge w/ harvest stuff
SJHdfg.df$RETURN_YEAR <- as.numeric(SJHdfg.df$RETURN_YEAR)
SJHdfg.df$RETURN_YEAR <- as.numeric(SJHdfg.df$RETURN_YEAR)
SJHdfg.df <- left_join(SJHdfg.df, straysCR, by = "RETURN_YEAR")

# back to the harvest numbers
# commercial harvest percentage
SJHdfg.df$TOTCOMM2 <- SJHdfg.df$SEINE + SJHdfg.df$GILLNET + SJHdfg.df$TROLL + SJHdfg.df$OTHERCOMM
  # TOTCOMM is recorded funky
SJHdfg.df$harvest <- rowSums(SJHdfg.df[, c( "TOTCOMM2",
                                            # "CR_CATCH", # cost recovery - known
                                            "SPORT",
                                            "OTHER",
                                            # "BROOD", # broodstock - known
                                            # "ESCAPE", # estimated escapement
                                            "SUBSIS",
                                            "OTHERNONCOMM")],
                             na.rm = TRUE)
SJHdfgHARVEST.df <- SJHdfg.df[-c(1, 2, 4:20, 22:27,29)]
SJHamp.df <- left_join(SJHamp.df, SJHdfgHARVEST.df, by = "RETURN_YEAR")

SJHamp.df$harvest_pct <- SJHamp.df$harvest / SJHamp.df$test_RO

# SJHamp.df$TEST <- SJHamp.df$test_RO*(1 - SJHamp.df$harvest_pct)
#   # this would be the same as just subtracting the harvest from test_RO

# Indian river data
indianr.df <- read_excel(here("data", "raw", "SITKA AREA HISTORIC PINK ESCAPEMENTS.xlsx"), sheet = "Sitka Sound", col_names = TRUE)

# drop other streams and extra rows from indianr.df
indianr.df <- indianr.df[-c(2:13, 15:20)]
indianr.df <- indianr.df[-c(1, 67:76), ]

# rename vars in indianr.df to match pinks.df
names(indianr.df)[names(indianr.df) == "11341019"] <- "IRpeak_count"
names(indianr.df)[names(indianr.df) == "...1"] <- "RETURN_YEAR"

indianr.df$IRpeak_count <- as.numeric(indianr.df$IRpeak_count)
indianr.df$RETURN_YEAR <- as.numeric(indianr.df$RETURN_YEAR)

# drop years prior to 1977
indianr.df <- indianr.df %>% filter(RETURN_YEAR >= 1977)

# merge in IR counts
SJHamp.df <- left_join(SJHamp.df, indianr.df, by = "RETURN_YEAR")

SJHamp.df$SJHeggs <- SJHamp.df$`Egg Take`
SJHamp.df$SJHfwSurv <- SJHamp.df$fwSurv
SJHamp.df$SJHocSurv <- SJHamp.df$ocSurv
SJHamp.df$SJHreleases <- SJHamp.df$releases
SJHamp.df$SJHreportedReturns <- SJHamp.df$returns
SJHamp.df$SJHcalculatedReturns <- round(SJHamp.df$SJHreleases * SJHamp.df$SJHocSurv)
SJHamp.df$SJHharvest <- SJHamp.df$harvest
SJHamp.df$SJHharvest_pct <- SJHamp.df$harvest_pct
SJHamp.df$SJHcr <- SJHamp.df$CR_CATCH
SJHamp.df$SJHcr_pctMark <- SJHamp.df$SJHcr_pct 

SJHamp.df <- SJHamp.df[-c(2:10, 12:16)]
SJHamp.df$SJHcr_hatcheryBorn <- round(SJHamp.df$SJHcr * SJHamp.df$SJHcr_pctMark)

data <- SJHamp.df[-c(5, 6, 8, 10:14)]

# natural log of count variables
# data$IRpeak_count <- log(data$IRpeak_count + 1)
# data$SJHeggs <- log(data$SJHeggs + 1)
# data$SJHreleases <- log(data$SJHreleases + 1)
# data$SJHcalculatedReturns <- log(data$SJHcalculatedReturns + 1)

# renaming thangs
data$broodYEAR <- data$`Brood Year`
data$releaseYEAR <- data$RETURN_YEAR - 1
data$returnYEAR <- data$RETURN_YEAR

data$R_returns <- data$IRpeak_count
data$H_smolts <- data$SJHreleases
data$H_returns <- data$SJHcalculatedReturns
data <- data[-c(1:6)]

data <- head(data, -1)
  # drop last row since it is all NA

# check correlation
vars <- data[, c("H_smolts", "H_returns", "R_returns")]
cor(vars, use ="pairwise.complete.obs")
  # somewhat shocking results
  # what does this do for me? nothing?

# natural log of count variables?
data$lnR_returns <- log(data$R_returns + 1)
data$lnH_smolts  <- log(data$H_smolts  + 1)
data$lnH_returns <- log(data$H_returns + 1)

# check correlation
lnvars <- data[, c("lnH_smolts", "lnH_returns", "lnR_returns")]
cor(lnvars, use ="pairwise.complete.obs")

# weird ass results, what about by cohort?
dataE <- subset(data, broodYEAR %% 2 == 0)
dataE <- head(dataE, -1)
  # missing values here
dataO <- subset(data, broodYEAR %% 2 == 1)

# check correlations - even
varsE <- dataE[, c("H_smolts", "H_returns", "R_returns")]
cor(varsE, use ="pairwise.complete.obs")

lnvarsE <- dataE[, c("lnH_smolts", "lnH_returns", "lnR_returns")]
cor(lnvarsE, use ="pairwise.complete.obs")

# check correlations - odd
varsO <- dataO[, c("H_smolts", "H_returns", "R_returns")]
cor(varsO, use ="pairwise.complete.obs")

lnvarsO <- dataO[, c("lnH_smolts", "lnH_returns", "lnR_returns")]
cor(lnvarsO, use ="pairwise.complete.obs")

# let's try applying simple instrumenting..
# no log, even
IV_s1E <- lm(H_returns ~ H_smolts, data = dataE)
summary(IV_s1E)
preds <- fitted(IV_s1E)
dataE$fitted_H_returns <- preds
IV_s2E <- lm(R_returns ~ fitted_H_returns, data = dataE)
summary(IV_s2E)

# log, even
IV_s1Eln <- lm(lnH_returns ~ lnH_smolts, data = dataE)
summary(IV_s1Eln)
preds <- fitted(IV_s1Eln)
dataE$fitted_lnH_returns <- preds
IV_s2Eln <- lm(lnR_returns ~ fitted_lnH_returns, data = dataE)
summary(IV_s2Eln)

# no log, odd
IV_s1O <- lm(H_returns ~ H_smolts, data = dataO)
summary(IV_s1O)
preds <- fitted(IV_s1O)
dataO$fitted_H_returns <- preds
IV_s2O <- lm(R_returns ~ fitted_H_returns, data = dataO)
summary(IV_s2O)

# log, odd
IV_s1Oln <- lm(lnH_returns ~ lnH_smolts, data = dataO)
summary(IV_s1Oln)
preds <- fitted(IV_s1Oln)
dataO$fitted_lnH_returns <- preds
IV_s2Oln <- lm(lnR_returns ~ fitted_lnH_returns, data = dataO)
summary(IV_s2Oln)
