#############################################
# SAMPLING – II : Population Mean
# Sample Size with Subgroups, Bias, Cost, Time
#############################################

# -------------------------------
# 1. INPUT PARAMETERS
# -------------------------------

# Number of subgroups
L <- 3

# Subgroup population proportions (W_h)
W <- c(0.4, 0.35, 0.25)

# Subgroup variances (S_h^2)
S2 <- c(16, 25, 9)
S <- sqrt(S2)

# Cost per observation in each subgroup
C <- c(10, 15, 8)

# Time per observation in each subgroup
T <- c(2, 3, 1.5)

# Sampling bias
B <- 0.5

# Confidence level (95%)
alpha <- 0.05
Z <- qnorm(1 - alpha/2)

# Allowable error
d <- 1.5

# -------------------------------
# 2. TOTAL SAMPLE SIZE
# -------------------------------

# Sample size formula adjusted for bias
n_total <- (Z^2 * sum(W * S2)) / (d^2 - B^2)

# Round up
n_total <- ceiling(n_total)

cat("Required Total Sample Size (n):", n_total, "\n")

# -------------------------------
# 3. OPTIMUM ALLOCATION
# (Cost + Time considered)
# -------------------------------

allocation_factor <- (W * S) / sqrt(C * T)
n_h <- n_total * allocation_factor / sum(allocation_factor)
n_h <- ceiling(n_h)

allocation_table <- data.frame(
  Subgroup = paste("Group", 1:L),
  Weight = W,
  Variance = S2,
  Cost = C,
  Time = T,
  Sample_Size = n_h
)

print(allocation_table)

# -------------------------------
# 4. CHECK TOTAL COST AND TIME
# -------------------------------

total_cost <- sum(n_h * C)
total_time <- sum(n_h * T)

cat("Total Survey Cost:", total_cost, "\n")
cat("Total Survey Time:", total_time, "\n")

# -------------------------------
# 5. PLOT 1: SAMPLE ALLOCATION
# -------------------------------

barplot(
  n_h,
  names.arg = paste("Group", 1:L),
  main = "Optimum Sample Allocation Across Subgroups",
  ylab = "Sample Size",
  xlab = "Subgroups",
  col = "steelblue"
)

# -------------------------------
# 6. PLOT 2: DESIGN OF EXPERIMENT
# (Flow Diagram using base R)
# -------------------------------

plot.new()
plot.window(xlim = c(0, 10), ylim = c(0, 10))

text(5, 9, "Define Objective\n(Estimate Population Mean)", cex = 0.9)
text(5, 8, "|")
text(5, 7.5, "Identify Subgroups (L)")
text(5, 6.8, "|")
text(5, 6.2, "Estimate Variance, Cost & Time")
text(5, 5.5, "|")
text(5, 4.9, "Adjust for Sampling Bias (B)")
text(5, 4.2, "|")
text(5, 3.6, "Compute Total Sample Size (n)")
text(5, 2.9, "|")
text(5, 2.3, "Optimum Allocation to Subgroups")
text(5, 1.6, "|")
text(5, 1, "Estimate Population Mean")

title("Design of the Experiment – Sampling II")



########################################################
# ASYNCHRONOUS ASSIGNMENT
# CLUSTER SAMPLING – POPULATION MEAN
# Statistics and Data Science
########################################################

# -------------------------------
# 1. INPUT PARAMETERS
# -------------------------------

# Total number of clusters available
N_clusters <- 50

# Variance between clusters
S_c2 <- 36          # cluster variance
S_c  <- sqrt(S_c2)

# Average cluster size
M <- 20

# Cost per cluster survey
Cost_cluster <- 120

# Time per cluster survey (hours)
Time_cluster <- 3

# Sampling bias
B <- 0.6

# Desired confidence level (95%)
alpha <- 0.05
Z <- qnorm(1 - alpha / 2)

# Allowable error
d <- 2

# -------------------------------
# 2. REQUIRED NUMBER OF CLUSTERS
# -------------------------------

# Sample size formula (number of clusters)
n_clusters <- (Z^2 * S_c2) / (d^2 - B^2)

# Round up
n_clusters <- ceiling(n_clusters)

cat("Required Number of Clusters:", n_clusters, "\n")

# -------------------------------
# 3. COST AND TIME CALCULATION
# -------------------------------

Total_Cost <- n_clusters * Cost_cluster
Total_Time <- n_clusters * Time_cluster

cat("Total Survey Cost:", Total_Cost, "\n")
cat("Total Survey Time (hours):", Total_Time, "\n")

# -------------------------------
# 4. CLUSTER SUMMARY TABLE
# -------------------------------

cluster_summary <- data.frame(
  Parameter = c(
    "Total Clusters Available",
    "Clusters Selected",
    "Average Cluster Size",
    "Variance Between Clusters",
    "Sampling Bias",
    "Cost per Cluster",
    "Time per Cluster"
  ),
  Value = c(
    N_clusters,
    n_clusters,
    M,
    S_c2,
    B,
    Cost_cluster,
    Time_cluster
  )
)

print(cluster_summary)

# -------------------------------
# 5. PLOT 1: CLUSTERS SELECTED
# -------------------------------

barplot(
  c(n_clusters, N_clusters - n_clusters),
  names.arg = c("Selected Clusters", "Not Selected"),
  col = c("steelblue", "lightgray"),
  main = "Cluster Selection Design",
  ylab = "Number of Clusters"
)

# -------------------------------
# 6. PLOT 2: COST & TIME IMPACT
# -------------------------------

cost_time <- data.frame(
  Measure = c("Total Cost", "Total Time"),
  Value = c(Total_Cost, Total_Time)
)

barplot(
  cost_time$Value,
  names.arg = cost_time$Measure,
  col = "darkseagreen",
  main = "Survey Resource Utilization"
)

# -------------------------------
# 7. PLOT 3: DESIGN OF EXPERIMENT
# (Flow Diagram)
# -------------------------------

plot.new()
plot.window(xlim = c(0, 10), ylim = c(0, 10))

text(5, 9, "Define Objective\n(Estimate Population Mean)", cex = 0.9)
text(5, 8, "|")
text(5, 7.5, "Identify Population Clusters")
text(5, 6.8, "|")
text(5, 6.2, "Estimate Cluster Variance (Sc²)")
text(5, 5.5, "|")
text(5, 4.9, "Specify Bias, Cost & Time")
text(5, 4.2, "|")
text(5, 3.6, "Compute Required Clusters (n)")
text(5, 2.9, "|")
text(5, 2.3, "Select Clusters Randomly")
text(5, 1.6, "|")
text(5, 1, "Estimate Population Mean")

title("Design of the Experiment – Cluster Sampling")

########################################################
# END OF CODE
########################################################

