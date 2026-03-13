#rm(list=ls())
library(corHMM)
library(OUwie)
library(parallel)

# setwd("~/2022_flower-size-houwie")
# setwd("~/Desktop/flower_fruit_correlations")
dat <- read.csv("petal_color_fruit_all_data.csv")[,2:5]
phy <- read.tree("tree.txt")

# organize data
shared_species <- intersect(dat$species, phy$tip.label)

all(shared_species %in% dat$species)
all(shared_species %in% phy$tip.label)

dat <- dat[match(shared_species, dat$species),]
phy <- keep.tip(phy, shared_species)
dat <- dat[match(phy$tip.label, dat$species),]
# log continuous data
dat[,4] <- log(dat[,4])

# testing for rate heterogeneity
# corhmm_fits <- corHMM:::fitCorrelationTest(phy, dat[,1:3]) 
# save(corhmm_fits, file = "corhmm_fits.Rsave")
# load("corhmm_fits.Rsave")
# corhmm_tbl <- corHMM:::getModelTable(corhmm_fits)

# Generate rate matrix
# Make a set of discrete and continuous models with rate heterogeneity
# discrete trait

# corhmm_fits <- corHMM:::fitCorrelationTest(phy, dat[,1:3]) 
# save(corhmm_fits, file = "corhmm_fits.Rsave")

load("corhmm_fits.Rsave")
cid_disc_model <- corhmm_fits$hidden_Markov_independent_model_fit$index.mat
corhmm_fits$hidden_Markov_independent_model_fit
# e.g. fleshy to dry is the same rate no matter the backgroun state (that's why it's independent)

# now setting up OU part
# Pure rate heterogeneity model for continuous and discrete
cid_oum_model <- col_oum_model <- fruit_oum_model<- full_oum_model<- getOUParamStructure("OUM", 4, 2, null.model = TRUE) # character independent model 
                                                                                                                         # (i.e. all observed states have the same optima)
#               1                2                3                4 
#   "dry|colored"      "fleshy|colored" "dry|white"   "fleshy|white" 

fruit_oum_model[3,c(1,3,5,7)] <- 3
fruit_oum_model[3,c(2,4,6,8)] <- 4
col_oum_model[3,c(1,2,5,6)] <- 3
col_oum_model[3,c(3,4,7,8)] <- 4
full_oum_model[3,c(1:8)] <- c(3:6)

# All models that were run
model_list <- list(list(2, cid_disc_model, "BM1"),
                   list(2, cid_disc_model, "OU1"),
                   list(2, cid_disc_model, col_oum_model),
                   list(2, cid_disc_model, fruit_oum_model),
                   list(2, cid_disc_model, full_oum_model),
                   list(2, cid_disc_model, cid_oum_model)) # the two is for two rate classes

names(model_list) <- c("bm1_8states_run2", "ou1_8states_run2", "oum_col_8states_run2", "oum_frt_8states_run2", "oum_full_8states_run2", "oum_cid_8states_run2")

# model_list <- list(list(1, disc_model, oum_color),
#                   list(1, disc_model, oum_model))
# names(model_list) <- c("oum_col", "oum_full")


quickFunc <- function(model_list, model_name){
  res <- hOUwie(phy, dat, model_list[[1]], model_list[[2]], model_list[[3]], nSim = 100, diagn_msg = TRUE, adaptive_sampling = FALSE, n_starts = 10, ncores = 10)
  file.name <- paste0("",model_name, ".Rsave")
  save(res, file=file.name)
}

mclapply(1:6, function(x) quickFunc(model_list[[x]], names(model_list)[x]), mc.cores = 20)

# all_model_res[[5]] <- hOUwie(phy, dat, model_set[[5]][[1]], model_set[[5]][[2]], model_set[[5]][[3]], nSim = 100, diagn_msg = TRUE, adaptive_sampling = TRUE, n_starts = 5, ncores = 5)
# 
# oum_bm1_res <- hOUwie(phy, dat, 1, disc_model, "BM1", FALSE, 100, diagn_msg = TRUE, adaptive_sampling = TRUE)
# oum_ou1_res <- hOUwie(phy, dat, 1, disc_model, "OU1", FALSE, 100, diagn_msg = TRUE, adaptive_sampling = TRUE)
# oum_col_res <- hOUwie(phy, dat, 1, disc_model, oum_color, FALSE, 100, diagn_msg = TRUE, adaptive_sampling = TRUE)
# oum_frt_res <- hOUwie(phy, dat, 1, disc_model, oum_fruit, FALSE, 100, diagn_msg = TRUE, adaptive_sampling = TRUE)
# oum_ful_res <- hOUwie(phy, dat, 1, disc_model, oum_model, FALSE, 100, diagn_msg = TRUE, adaptive_sampling = TRUE)
# oum_cid_res <- hOUwie(phy, dat, 2, cid_disc_model, cid_oum_model, FALSE, 100, diagn_msg = TRUE, adaptive_sampling = TRUE)
