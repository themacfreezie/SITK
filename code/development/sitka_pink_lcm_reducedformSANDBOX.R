## SET WORKING DIR & PACKAGES
library(here)
library(MARSS)
library(panelr)
library(readxl)
library(tidyverse)

# set loc
here::i_am("code/development/sitka_pink_lcm_reducedformSANDBOX.R")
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
data$IRpeak_count <- log(data$IRpeak_count + 1)
data$SJHeggs <- log(data$SJHeggs + 1)
data$SJHreleases <- log(data$SJHreleases + 1)
data$SJHcalculatedReturns <- log(data$SJHcalculatedReturns + 1)

# add NA columns for unobserved variables
data$IRsmolts <- NA
data$IReggs <- NA

# sticking with return year as year for now..
data <- data[-c(1)]
data$year <- data$RETURN_YEAR
data$R_eggs <- data$IReggs
data$R_smolts <- data$IRsmolts
data$R_returns <- data$IRpeak_count
data$H_eggs <- data$SJHeggs
data$H_smolts <- data$SJHreleases
data$H_returns <- data$SJHcalculatedReturns
data <- data[-c(1:7)]

# set data long
data <- cbind(
  year = rep(data$year, 6),
  stack(data[, c("R_eggs", "R_smolts", "R_returns", "H_eggs", "H_smolts", "H_returns")])
)
names(data)[names(data) == "ind"] <- "measure"
names(data)[names(data) == "values"] <- "ct"

data <- panel_data(data, id = measure, wave = year)
Wdata <- widen_panel(data, separator = "_")

# drop eggs
Wdata <- Wdata[-c(1, 4),]

# grab years
years <- names(Wdata)
years <- years[-1]
years <- substring(years, first=4, last=7)

# grab states
states <- as.data.frame(Wdata$measure)

# convert counts to matrix
data_matrix <- data.matrix(Wdata[2:ncol(Wdata)])

## let's try to MARSS this sucker out and see what happens..
# model list
z.model <- "identity"
u.model <- "zero"
a.model <- "zero"
x.model <- "unequal"
v.model <- "zero"

C <- t(matrix(list(
  0, "1*b",     
  "2+1*c+-1*d+-1*e", "1*e",    
  0, 0,     
  "2+1*c+-1*g+-1*f", "1*f"
), 4, 2))
c <- matrix(1, 2, 1)

# B relates eggs -> smolts -> returns
# Row 1: R_smolts <- R_returns (row 2)
# Row 2: R_returns<- R_smolts (row 1)
# Row 3: H_smolts <- unobserved
# Row 4: H_returns<- H_smolts (row 3)

b.model <- matrix(list(
  0, 1, 0, 0,   # R_smolts(t) = 1*R_returns(t-1)   
  1, 0, 0, 0,   # R_returns(t)= 1*R_smolts(t-1)  
  0, 0, 0, 0,   # H_smolts(t) = 1*H_returns(t-1)    
  0, 0, 1, 0    # H_returns(t)= 1*H_smolts(t-1) 
), nrow = 4, ncol = 4, byrow = TRUE)

# big C little c
C.model <- C
c.dummy <- c

# Q
q.model <- matrix(list(0), 4, 4)
q.model[2, 2] <- "Qr"
# q.model[3, 3] <- "Q"
q.model[2, 4] <- "P"
q.model[4, 4] <- "Qh"
# q.model[6, 6] <- "Q"
q.model[4, 2] <- "P"
# this differs from Mark's model - different process error terms

# R
r.model <- matrix(list(0), 4, 4)
diag(r.model) <- list(1e-6, "Rr", "Hm", "Hr")
  # only assumes observation error w/ river surveys
  # probably there is some error in hatchery counts of eggs, smolts, returns

## OR ##
# r.model <- matrix(list(0), 4, 4)
# diag(r.model) <- list(1e-6, "Rr", 1e-4, 1e-4)

model.list <- list(
  B = b.model 
  , U = u.model
  , Q = q.model
  , Z = z.model 
  , A = a.model 
  , R = r.model
  , x0 = x.model 
  , V0 = v.model 
  , tinitx = 1
  , C = C.model
  , c = c.dummy
)

# run modelo
ssm <- MARSS(data_matrix,
             model = model.list,
             control=list(maxit=10000),
             method = "BFGS"
             # method = "kem"
)

# bootstrap
boot <- MARSSboot(ssm
                 , nboot=100
                 , output="parameters"
                 , sim = "parametric"
                 # , param.gen="hessian"
)

# grab bootstrap parameter estimates
df <- boot$boot.params
df <- data.frame(t(df))
df <- df[, -c(1:8, 10, 12:ncol(df))]

df %>%
  select(where(is.numeric)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
  ggplot(aes(x = variable, y = value)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_boxplot() +
  coord_cartesian(ylim = c(-0.1, 0.1)) 


## NOW LET'S TRY WITH SIMULATED DATA (KNOWN PARAMETERS)
