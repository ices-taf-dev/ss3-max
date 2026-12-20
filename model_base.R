# Run base model analysis, write results

# Before: ss3 (boot/data)
# After:  jitters.rds, model.rds, retroModels.rds (model)

library(icesTAF)
suppressMessages(library(r4ss))

mkdir("model")

# Get model executable
software <- dir("boot/software/ss3")
if(os.linux()) {
  exe.original <- grepv("ss.*\\.exe$", software, invert=TRUE)
} else if(os.windows()) {
  exe.original <- grepv("ss.*\\.exe$", software)
} else {
  stop("this workflow requires Linux or Windows to run")
}
if(length(exe.original) != 1)
  stop("unclear what ss3 executable to use")
exe <- if(os.windows()) "ss3.exe" else "ss3"
mkdir("model/ss3")
from <- file.path("boot/software/ss3", exe.original)
to <- file.path("model/ss3", exe)
cp(from, to)

# Get input files
cp("boot/data/ss3", "model")

# Run model
path <- "model/ss3"
modelname <- "sardine"
run(path, show_in_console=TRUE)

# Fit bias ramp
model <- SS_output(path, forecast=FALSE)
SS_fitbiasramp(model, newctl=file.path(path, paste0(modelname, "_new.ctl")),
               oldctl=file.path(path, paste0(modelname, ".ctl")), plot=FALSE)

# Modify starter to use new control
starter <- SS_readstarter(file.path(path, "starter.ss"))
starter$ctlfile <- paste0(modelname, "_new.ctl")
SS_writestarter(starter, dir=path, overwrite=TRUE)

# Rerun
run(path, show_in_console=TRUE, skipfinished=FALSE)

# Run jitter
Njitter <- 50
mkdir(file.path(path, "jitter"))
copy_SS_inputs(path, file.path(path, "jitter"))
cp(file.path(path, exe), file.path(path, "jitter"))
jitters <- jitter(file.path(path, "jitter"), Njitter=Njitter,
                  jitter_fraction=0.1, extras="-nohess")

# Run retro
retro(path, show_in_console=TRUE, overwrite=FALSE, skipfinished=FALSE)
retroDirs <- file.path(path, "retrospectives", paste0("retro", 0:-5))
retroModels <- SSgetoutput(dirvec=retroDirs, modelnames=basename(retroDirs))

# Save results
saveRDS(jitters, "model/jitters.rds")
saveRDS(model, "model/model.rds")
saveRDS(retroModels, "model/retroModels.rds")
