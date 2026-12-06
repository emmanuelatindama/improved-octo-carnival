#########  Dissolution function                                 ####
#  Authors: Jim Pratt, John Szumiloski, Olga Yee

# the criteria for passing each stage are taken from USP-711_IR_spec table highlighted

#       | additional |
# Stage |  sampled   |  criterion

#  1    |      6     | Each unit is not less than Q + 5%.
#------------------------------------------------------------------------------------- -
#  2    |      6     | Average of 12 units (S1 + S2) is equal to or greater than Q, 
#       |            |    and no unit is less than Q-15%.
#------------------------------------------------------------------------------------- -
#  3    |     12     | Average of 24 units (S1 + S2 +S3) is equal to or greater than Q, 
#       |            |  not more than 2 units are less than Q-15%, and no unit is less than Q-25%.

# Continue testing until a stage passes.  If none pass, the test fails

# Q=80; mu=100; sigmaB=2; sigmaW=2; simsiz=100; ntabs1=6; ntabs2=6; ntabs3=12

simdisso<-function(Q=80,mu=100,sigmaB=2,sigmaW=2,simsiz=100000,ntabs1=6,ntabs2=6,ntabs3=12,seed=123456){
  # mu - process mean, assumed fixed
  # sigmaB - between batch standard deviation
  # sigmaW - within batch standard deviation
  # Q - Q-level for aplying USP-711
  # simsize - number of batches to simulate
  # ntabs1, ntabs2, ntabs3 - number of tablets per batch at steps 1, 2 and 3
  
  set.seed(seed)
  
  ntabs<-ntabs1+ntabs2+ntabs3
  
  # random batch effects generated and added to the process mean
  beffects <- rnorm(simsiz, mean=mu, sd=sigmaB)
  
  # initialize simulation matrix with batch means and recycle to full size
  batchsim <- matrix(beffects, nrow=simsiz, ncol=ntabs, byrow=FALSE)	
  
  # add within batch random sample 
  batchsim <- batchsim + matrix(rnorm(simsiz*ntabs, mean=0, sd=sigmaW), nrow=simsiz, ncol=ntabs)
  
  hist(batchsim,main="Probability distribution @30min,Q=80",xlab= "%Dissolution", xlim = c(50,120))
  
  # Stage 1 assessment : each unit among first ntabs1 units is not less than Q + 5%
  # programming logic: call to rowSums will add up number of tabs among first ntabs1 that are below Q+5 
  #						within each row (aka batch), and we simply check if this is 0 for each batch
  pass1<- rowSums(batchsim[, 1:ntabs1] < (Q+5))==0
  
  # Stage 2 assessment :  Average of first ntabs1+ntabs2 units is NLT Q, 
  #                       AND no unit is less than Q-15%.
  # programming logic: call to rwoMeans computes average of tabs for each batch, which we compare to Q
  #                    and call to rowSums will add up number of tabs among first ntabs1+ntabs2 that are below Q-15 
  #						 within each row (aka batch), and we simply check if this is 0 for each batch
  pass2 <- (rowMeans(batchsim[, 1:(ntabs1+ntabs2)]) >= Q) & (rowSums(batchsim[, 1:(ntabs1+ntabs2)] < (Q-15))==0)
  
  # Stage 3 assessment : Average of all units is NLT Q, 
  #                      AND not more than 2 units are less than Q-15%, 
  #                      AND no unit is less than Q-25%
  # programming logic: call to rowMeans computes average of tabs for each batch, which we compare to Q
  #                    first call to rowSums will add up number of tabs among all tabs that are below Q-15 
  #						 within each row (aka batch), and we simply check if this is at most 2 for each batch
  #                    second call to rowSums will add up number of tabs among all tabs that are below Q-25 
  #						 within each row (aka batch), and we simply check if this is 0 for each batch
  
  pass3 <- (rowMeans(batchsim[, 1:ntabs]) >= Q) & 	(rowSums(batchsim[, 1:(ntabs)] < (Q-15))<=2) & 
    (rowSums(batchsim[, 1:(ntabs)] < (Q-25))==0)
  
  # cond.prob[1] will have proportion of batches passing Stage 1
  # cond.prob[2] will have proportion of batches failing Stage 1 but passing Stage 2
  # cond.prob[3] will have proportion of batches failing Stages 1 & 2 but passing Stage 3
  
  cond.prob<-sapply(list(pass1, pass2[!pass1], pass3[!pass1 & !pass2]), mean)
  
  # probs[1] will have proportion of all batches passing, and doing so at Stage 1
  # probs[2] will have proportion of all batches passing, and doing so at Stage 2
  # probs[3] will have proportion of all batches passing, and doing so at Stage 3
  # sum(probs) will be proportion of all batches passing, regardless of stage
  # 1-sum(probs) will be proportion of all batches failling all 3 stages
  
  probs<-c(cond.prob[[1]],(1-cond.prob[1])*cond.prob[2],(1-cond.prob[1]-(1-cond.prob[1])*cond.prob[2])*cond.prob[3])
  
  
  # include Q, mean, st.d.s, number of sims in function output table
  
  parms <- matrix(c(Q, mu, sigmaB, sigmaW, simsiz, rep(NA, 10)), byrow=TRUE,  nrow=3, ncol=5)
  
  fn.out <- matrix(NA, nrow=3, ncol=3)
  fn.out[1,] <- cond.prob
  fn.out[2,] <- probs
  fn.out[3,] <- c(NA, NA, sum(probs, na.rm=TRUE))
  
  
  fn.out <- cbind(parms, fn.out)
  rownames(fn.out)[1:3] <- c("cond.prob", "probs", "overall prob")
  colnames(fn.out) <- c("Q", "Process Mean", "St.d.(between)", "St.d.(within)", 
                        "Number of sims", "Prob (Stage I)", "Prob (Stage II)", "Prob (Stage III)")
  fn.out
  
} # end of simdisso function

#########  Parameter estimation (REML)                          ####
#  Added 2026-09-16 (E. Atindama): estimate mu, sigmaB and sigmaW from raw dissolution data
#  with the same estimator as the Domino dissolution app, then feed them to simdisso().
#
#  Model: one-way random-effects model fitted by REML (lme4::lmer)
#            y_ij = mu + b_i + e_ij,   b_i ~ N(0, sigmaB^2),  e_ij ~ N(0, sigmaW^2)
#         where i indexes Batch and j the individual dissolution units (vessels).
#     mu     = fixed intercept
#     sigmaB = between-batch (random-effect) standard deviation
#     sigmaW = within-batch (residual) standard deviation
#     total  = sqrt(sigmaB^2 + sigmaW^2)   (reported in the memo "Std. Dev" column)
#  All rows in the supplied data (e.g. all timepoints within a storage condition) are pooled;
#  the only grouping factor is Batch.
#  Verified against Domino app output (study 26-0180, 85Q @ 30 min): mean, sigmaB, sigmaW and
#  all stage probabilities agree to 4 decimals.

estimate_disso_vc <- function(data, value_col, batch_col = "Batch") {
  # data      - data.frame of raw dissolution results (one row per unit / vessel)
  # value_col - name of the column holding % dissolved at the timepoint of interest (e.g. "30min")
  # batch_col - name of the batch column
  if (!requireNamespace("lme4", quietly = TRUE)) stop("Package 'lme4' is required for REML estimation.")
  dd <- data.frame(y = as.numeric(data[[value_col]]), Batch = factor(data[[batch_col]]))
  dd <- dd[!is.na(dd$y), ]
  if (nlevels(droplevels(dd$Batch)) < 2) stop("At least 2 batches are required to estimate sigmaB.")
  fit <- lme4::lmer(y ~ 1 + (1 | Batch), data = dd, REML = TRUE)
  vc  <- as.data.frame(lme4::VarCorr(fit))
  sigmaB <- vc$sdcor[vc$grp == "Batch"]
  sigmaW <- vc$sdcor[vc$grp == "Residual"]
  list(mu = unname(lme4::fixef(fit)[1]), sigmaB = sigmaB, sigmaW = sigmaW,
       total_sd = sqrt(sigmaB^2 + sigmaW^2), n_obs = nrow(dd), n_batches = nlevels(droplevels(dd$Batch)), fit = fit)
}

run_simdisso <- function(data, value_col, Q, batch_col = "Batch", condition_col = NULL, condition = NULL,
                         simsiz = 100000, ntabs1 = 6, ntabs2 = 6, ntabs3 = 12, seed = 123456) {
  # Estimates (mu, sigmaB, sigmaW) by REML from `data` and runs simdisso().
  # condition_col / condition - optional filter, e.g. condition_col = "Condition", condition = "25C60RH".
  #                             Leave NULL to pool all rows (the "Combined" case).
  if (!is.null(condition_col) && !is.null(condition)) data <- data[data[[condition_col]] %in% condition, ]
  est <- estimate_disso_vc(data, value_col, batch_col)
  sim <- simdisso(Q = Q, mu = est$mu, sigmaB = est$sigmaB, sigmaW = est$sigmaW,
                  simsiz = simsiz, ntabs1 = ntabs1, ntabs2 = ntabs2, ntabs3 = ntabs3, seed = seed)
  list(estimates = est[c("mu", "sigmaB", "sigmaW", "total_sd", "n_obs", "n_batches")], simdisso = sim)
}

# call the function
# (a) parameters supplied directly, as before
out <- simdisso(75,90.4,1.8,6.2,100000,6,6,12,seed=123456)

# (b) parameters estimated by REML from raw data, then simulated  (uncomment and edit the path to use)
# disso <- read.csv("dissolution.csv", check.names = FALSE)              # columns e.g. Condition, Batch, 20min, 30min, ...
# res   <- run_simdisso(disso, value_col = "30min", Q = 85, condition_col = "Condition", condition = "25C60RH")
# res$estimates          # mu, sigmaB, sigmaW, total_sd, n_obs, n_batches
# res$simdisso           # standard simdisso() output table
# res_all <- run_simdisso(disso, value_col = "30min", Q = 85)             # Combined (all conditions pooled)
