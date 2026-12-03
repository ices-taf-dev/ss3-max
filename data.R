# Prepare data, write CSV data tables

# Before: ss3 (boot/data)
# After:  catage.csv, catch.csv, fecundity.csv, inputs.RData, maturity.csv,
#         natage_idx_b1plus.csv, natmort.csv, ntotal_idx_b1plus.csv,
#         survey_depm.csv, survey_recruits.csv, wcatch.csv, wstock.csv (data)

library(icesTAF)
suppressMessages(library(r4ss))

mkdir("data")

# Read data into r4ss object
inputs <- SS_read("boot/data/ss3")

# Extract data
natmort <- inputs$ctl$natM
names(natmort) <- sub("Age_", "", names(natmort))

# Catch at age
catage <- subset(inputs$dat$agecomp,
                 fleet == 1 & year >= inputs$dat$styr &
                 year < inputs$dat$endyr,
                 grep("[0-9]+|y", names(inputs$dat$agecomp)))

# Catch
catch <- subset(inputs$dat$catch, year >= inputs$dat$styr, c("year", "catch"))

# Numbers at age in acoustic survey
natage_idx_b1plus <- subset(inputs$dat$agecomp,
                            fleet == 2 &
                            year %in% inputs$dat$styr:inputs$dat$endyr,
                            grep("[0-9]+|y", names(inputs$dat$agecomp)))
names(natage_idx_b1plus) <- sub("^a", "", names(natage_idx_b1plus))

# Total numbers in acoustic survey
ntotal_idx_b1plus <- subset(inputs$dat$CPUE, index == 2, c("year", "obs"))

# SSB estimated in DEPM survey
survey_depm <- subset(inputs$dat$CPUE, index == 3, c("year", "obs"))

# Total numbers in recruit survey
survey_recruits <- subset(inputs$dat$CPUE, index == 4, c("year", "obs"))

# Weight at age in catch
wcatch <- subset(inputs$wtatage,
                 fleet == 1 & year %in% inputs$dat$styr:inputs$dat$endyr,
                 grep("[0-9]+|y", names(inputs$wtatage)))

# Weight at age in stock
wstock <- subset(inputs$wtatage,
                 fleet == 3 & year %in% inputs$dat$styr:inputs$dat$endyr,
                 grep("[0-9]+|y", names(inputs$wtatage)))

# Fecundity
fecundity <- subset(inputs$wtatage,
                    fleet == -2 & year %in% inputs$dat$styr:inputs$dat$endyr,
                    grep("[0-9]+|y",names(inputs$wtatage)))

# Maturity
maturity <- cbind(year=inputs$dat$styr:inputs$dat$endyr,
                  fecundity[,-1]/wstock[,-1])
maturity[,2] <- 0

# Save inputs
saveRDS(inputs, "data/inputs.RData")

# Write tables
write.taf(natmort, dir="data")
write.taf(catage, dir="data")
write.taf(catch, dir="data")
write.taf(natage_idx_b1plus, dir="data")
write.taf(ntotal_idx_b1plus, dir="data")
write.taf(survey_depm, dir="data")
write.taf(survey_recruits, dir="data")
write.taf(wcatch, dir="data")
write.taf(wstock, dir="data")
write.taf(fecundity, dir="data")
write.taf(maturity, dir="data")
