library(readxl)

df = read_xlsx("/mnt/Mezigdomide_7ctBlister_21ct_Bottle.xlsx")


set.seed(43)

Q <- 80 # Your products spec

# Filter dataset (e.g., Strength = 10, Condition = 'RT', Time = 12)
df_sub <- subset(df, Packaging == "21-ct Bottle")

mu <- mean(vals, na.rm=TRUE)
sigma <- sd(vals, na.rm=TRUE)

num_sim <- 10800
stage_pass <- matrix(0, nrow=num_sim, ncol=3)
stage1_fail <- 0
stage2_fail <- 0
stage2_pass <- 0
stage3_pass <- 0

# --- MONTE CARLO SIMULATION ---
for (i in 1:num_sim) {
  # Stage 1
  s1 <- rnorm(6, mean=mu, sd=sigma)
  if (all(s1 >= Q + 5)) {
    stage_pass[i, 1] <- 1
  } else {
    stage1_fail <- stage1_fail + 1
    # Stage 2
    s2 <- c(s1, rnorm(6, mean=mu, sd=sigma))
    if (mean(s2) >= Q &&
        sum(s2 < (Q - 15)) <= 2 &&
        all(s2 >= (Q - 25))) {
      stage_pass[i, 2] <- 1
      stage2_pass <- stage2_pass + 1
    } else {
      stage2_fail <- stage2_fail + 1
      # Stage 3
      s3 <- c(s2, rnorm(12, mean=mu, sd=sigma))
      if (mean(s3) >= Q &&
          sum(s3 < (Q - 15)) <= 2 &&
          all(s3 >= (Q - 25))) {
        stage_pass[i, 3] <- 1
        stage3_pass <- stage3_pass + 1
      }
    }
  }
}

# --- RESULTS ---
stage1_rate <- mean(stage_pass[,1])
stage2_rate <- mean(stage_pass[,2])
stage3_rate <- mean(stage_pass[,3])
overall_rate <- mean(rowSums(stage_pass) > 0)

p_stage2_given_fail1 <- if(stage1_fail > 0) stage2_pass / stage1_fail else NA
p_stage3_given_fail2 <- if(stage2_fail > 0) stage3_pass / stage2_fail else NA

cat(sprintf("Stage 1 Pass Rate: %.3f\n", stage1_rate))
cat(sprintf("Stage 2 Pass Rate: %.3f\n", stage2_rate))
cat(sprintf("Stage 3 Pass Rate: %.3f\n", stage3_rate))
cat(sprintf("Overall Batch Pass Rate: %.3f\n", overall_rate))
cat(sprintf("P(Pass Stage 2 | Fail Stage 1): %.3f\n", p_stage2_given_fail1))
cat(sprintf("P(Pass Stage 3 | Fail Stage 2): %.3f\n", p_stage3_given_fail2))
