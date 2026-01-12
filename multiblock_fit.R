rm(list = ls())
setwd("c:/Users/TBOV/OneDrive - Novo Nordisk/Documents/PhD/CAPE_lab/paper_code")
source("SMBPLS.R")

# Load packages
library(multiblock)
library(readxl)
library(dplyr)
library(recipes)
library(ggplot2)
library(tidyr)
library(matlib)
library(reshape2)
library(caret)
library(plsVarSel)

###################################################################################################################
# Load data 
###################################################################################################################

# Load data blocks
X1 <- read_excel("X1.xlsx")
M2 <- read_excel("M2.xlsx")
X2 <- read_excel("X2.xlsx")
Y <- read_excel("Y.xlsx")

# Initial plots for X1 ############################################################################################

# Prepare data for ggplot
plot_data <- data.frame(
  B = X1[, 3],  
  Label = ifelse(X1[, 7] == 0, "training", "testing")  
)

# Create the histogram
p_B <- ggplot(plot_data, aes(x = B, fill = Label)) +
  geom_histogram(bins = 15, alpha = 0.5, color = "black", size = 0.2,
                 aes(y = after_stat(density)), position = "identity") +
  scale_fill_manual(values = c("training" = "#0072B2", "testing" = "#D55E00")) +
  labs(
    x = expression(C[B] ~ "[mol/m"^3 * "]"),
    y = "Density",
    fill = NULL
  ) +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.text = element_text(size = 12),
    legend.position = "bottom",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_blank()
  )

p_B
ggsave("component_B_plot.svg", plot = p_B, width = 3, height = 4, units = "in", dpi = 300)

# Initial plots for M2 and X2 #####################################################################################

# Extract E component columns and reshape to long format
component_long <-  X2 %>%
  select(matches("^E_\\d+$"), Label) %>%
  mutate(row_id = 1:n()) %>%
  pivot_longer(cols = matches("^E_\\d+$"), 
               names_to = "variable", 
               values_to = "value") %>%
  separate(variable, into = c("component_type", "time_stamp"), sep = "_") %>%
  mutate(time_stamp = as.numeric(time_stamp)) %>%
  filter(!is.na(value)) %>%
  rename(dataset_type = Label) %>%
  mutate(max_time_stamp = max(time_stamp),
         time_stamp_normalized = time_stamp * max(X2$t2) / max_time_stamp)

# Extract E_fit component columns and reshape to long format (training only)
training_rows <-  which(X2$Label %in% c("training"))
fit_long <- M2[training_rows, ] %>%
  select(matches("^E_fit_\\d+$")) %>%
  mutate(row_id = training_rows) %>%
  pivot_longer(cols = matches("^E_fit_\\d+$"), 
               names_to = "variable", 
               values_to = "value") %>%
  separate(variable, into = c("component_type", "fit_type", "time_stamp"), sep = "_") %>%
  mutate(time_stamp = as.numeric(time_stamp)) %>%
  filter(!is.na(value)) %>%
  mutate(max_time_stamp = max(component_long$time_stamp),
         time_stamp_normalized = time_stamp * max(X2$t2) / max_time_stamp)

okabe_ito <-  c(
  training = "#0072B2",  # blue
  testing  = "#D55E00",  # vermillion
  train    = "#0072B2",
  test     = "#D55E00"
)

shape_map <- c(
  training = 21, testing = 24,  # 21=circle, 24=triangle (fillable)
  train    = 21, test    = 24
)

p_E <-  component_long %>%
  ggplot(aes(x = time_stamp_normalized, y = value)) +
  geom_line(
    data = fit_long,
    aes(group = row_id, linetype = "Avg KD fit"),
    color = "grey50", alpha = 0.6, linewidth = 0.4
  ) +
  geom_point(
    aes(fill = dataset_type, shape = dataset_type),
    size = 1.4, alpha = 0.8, color = "white", stroke = 0.25
  ) +
  stat_summary(
    data = fit_long,
    aes(x = time_stamp_normalized, y = value),
    fun = median, geom = "line",
    color = "black", linewidth = 0.7
  ) +
  scale_fill_manual(values = okabe_ito, name = "Dataset") +
  scale_shape_manual(values = shape_map, name = "Dataset") +
  scale_linetype_manual(
    values = c("Avg KD fit" = "solid"),
    labels = "Avg KD fit", name = NULL
  ) +
  labs(
    x = expression("Time [min]"),
    y = expression(C[E] ~ "[mol/m"^3 * "]")
  ) +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text  = element_text(size = 12),
    legend.text = element_text(size = 12),
    legend.position = "bottom",
    legend.box = "horizontal",     # place separate legends side by side
    legend.box.just = "center",
    legend.spacing.x = unit(0.15, "cm"),
    legend.key.height = unit(0.15, "lines"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    axis.line = element_blank()
  ) +
  guides(
    # Dataset legend: keep vertical stacking
    fill = guide_legend(order = 1, direction = "vertical", ncol = 1, byrow = TRUE,
                        override.aes = list(alpha = 1, size = 2.5, color = "white", stroke = 0.25)),
    shape = guide_legend(order = 1, direction = "vertical", ncol = 1, byrow = TRUE),
    # Avg KD fit legend: to the right, arranged horizontally
    linetype = guide_legend(order = 2, direction = "horizontal",
                            override.aes = list(alpha = 1, color = "black", linewidth = 0.7))
  ) +
  scale_y_continuous(limits = c(600, 1000))

print(p_E)

ggsave("component_E_plot.svg", plot = p_E, width = 3, height = 4, units = "in", dpi = 300)

# Initial plots for Y #############################################################################################

# Prepare data for ggplot
plot_data <- data.frame(
  E_pur = Y[, 1],  # Column 1 is purity values
  Label = ifelse(Y[, 2] == 0, "training", "testing")  # Column 2 is label
)
p_Y <- ggplot(plot_data, aes(x = E_pur, fill = Label)) +
  geom_histogram(
    bins = 15, alpha = 0.5, color = "black", size = 0.2,
    aes(y = after_stat(density)), position = "identity"
  ) +
  geom_vline(
    aes(xintercept = 80, linetype = "Target: 80%"),
    color = "blue", size = 0.7
  ) +
  scale_fill_manual(values = c("training" = "#0072B2", "testing" = "#D55E00"), name = "Dataset") +
  scale_linetype_manual(values = c("Target: 80%" = "solid"), name = "Target") +
  labs(
    x = "Final Purity [%]",
    y = "Density",
    fill = NULL
  ) +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text  = element_text(size = 12),
    legend.text = element_text(size = 12),
    legend.title = element_blank(),
    legend.position = "bottom",
    legend.box = "vertical",
    # Make the two separate legends sit as close as possible
    legend.box.margin = margin(2, 0, 0, 0),
    legend.margin = margin(2, 0, 0, 0),
    legend.spacing = unit(0.2, "pt"),
    legend.spacing.y = unit(1, "pt"),
    legend.key.height = unit(1, "lines"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_blank()
  ) +
  guides(
    linetype = guide_legend(order = 1, direction = "horizontal"),
    fill     = guide_legend(order = 2, nrow = 1, byrow = TRUE, direction = "horizontal")
  )

p_Y

ggsave("purity_E_plot.svg", plot = p_Y, width = 3, height = 4.12, units = "in", dpi = 300)
  
# Preprocessing ###################################################################################################

# Test data 
indices <- which(Y$Label == 1)

# Remove the labels
X1$Label <- NULL
M2$Label <- NULL
X2$Label <- NULL
Y$Label <- NULL

# Identify A_ and B_ columns
A_cols <- grep("^A_", names(M2))

# Function to find first NA column index within a set of columns for each row
first_na_index <- function(row, cols) {
  na_indices <- which(is.na(row[cols]))
  if (length(na_indices) == 0) {
    return(NA) # Or 0, depending on your preference
  } else {
    return(na_indices[1]) # first occurrence
  }
}

# Apply function to each row, for A_ and B_ columns
trim_group_after_min_na <- function(df, groups) {
  for (grp in groups) {
    group_cols <- grep(paste0("^", grp), names(df))
    # For each row, get the index of first NA in the group
    first_na_index <- function(row) {
      na_idx <- which(is.na(row[group_cols]))
      if (length(na_idx) == 0) Inf else na_idx[1]
    }
    min_na_idx <- min(apply(df, 1, first_na_index))
    if (is.infinite(min_na_idx)) next  # keep all if no NA in group
    # Remove columns for this group after min_na_idx
    df <- df[, c(setdiff(1:ncol(df), group_cols[min_na_idx:length(group_cols)]))]
  }
  df
}

groups <- c("A_", "B_", "C_", "D_", "E_", "F_")

M2 <- trim_group_after_min_na(M2, groups)
X2 <- trim_group_after_min_na(X2, groups)

# Define data block structure 
X1 <- as.matrix(X1)
M2 <- as.matrix(M2)
X2 <- as.matrix(X2)
Y <- as.matrix(Y)

# Move initial conditions to M2
M2 <- cbind(M2, X2[, c('t2','T2','D0')])
which(colnames(X2)==c('t2','T2','D0'))
X2 <- X2[, -c(43,44,45)]

# Organize blocks 
data_block <- list(X1 = X1, 
                   M2 = M2, 
                   X2 = X2,
                   Y = Y)

plot(X2[,'F_4'], M2[,'F_fit_4'])

###################################################################################################################
# Off-line fit 
###################################################################################################################

# Split into training and test sets across all blocks
data_block_train <- lapply(data_block, function(x) x[-indices, ])
data_block_test <- lapply(data_block, function(x) x[indices, ])
data_block_train$Y <- as.matrix(data_block_train$Y)
data_block_test$Y <- as.matrix(data_block_test$Y)

# Scale training data 
data_block_train <- block.preprocess(data_block_train, fun= "autoscale")

# Run SOPLS #######################################################################################################
so_pls <- sopls(Y ~ X1 + M2 + X2, 
                data = data_block_train, 
                ncomp=c(6,6,6), 
                max_comps=18, 
                validation="CV", 
                segments=100)

maageSeq(so_pls, c(4,6,2), expl_var = FALSE)

# Måge plot
svg("maageSeq_plot.svg", width = 3.8, height = 4.5)
maageSeq(so_pls, c(4,6,2), expl_var = FALSE)
dev.off()

# Extract fitted values for the training data (full model)
fits <- so_pls$fitted[,,"4,6,2"]

# RMSE if needed 
rmse <- sqrt(mean((data_block_train$Y - fits)^2))

# Plot training data actual values and fitted values
plot(data_block_train$Y, fits, main = "Training Data - Scatterplot",
     xlab = "Y Actual", ylab = "Y Fitted",
     xlim = c(-2, 2), ylim = c(-2, 2), pch = 20, cex = 1)
abline(0, 1, col = "red", lwd = 4)  # Line of equality (red)

# CVANOVA
summary(cva <- cvanova(so_pls, "4,6,2", absres=FALSE))
plot(cva)
cva$tukey
errs <- RMSEP(so_pls)

# Manual calculation of CIs and p-values
qcrit <- qtukey(1 - 0.05, 3, 198)
half <-  (qcrit / sqrt(2)) * 0.05002
lower <- abs(1-errs['4,0,0']) - half
upper <- abs(1-errs['4,0,0']) + half
ptukey(abs(1-errs['4,0,0'])/(0.05002/sqrt(2)), 3, 198, lower.tail=FALSE)
1-abs(1-errs['4,0,0'])
1-lower
1-upper

lower <- abs(errs['4,0,0']-errs['4,6,0']) - half
upper <- abs(errs['4,0,0']-errs['4,6,0']) + half
ptukey(abs(errs['4,0,0']-errs['4,6,0'])/(0.05002/sqrt(2)), 3, 198, lower.tail=FALSE)
errs['4,0,0']-abs(errs['4,0,0']-errs['4,6,0'])
errs['4,0,0']-lower
errs['4,0,0']-upper

lower <- abs(errs['4,6,0']-errs['4,6,2']) - half
upper <- abs(errs['4,6,0']-errs['4,6,2']) + half
ptukey(abs(errs['4,6,0']-errs['4,6,2'])/(0.05002/sqrt(2)), 3, 198, lower.tail=FALSE)
errs['4,6,0']-abs(errs['4,6,0']-errs['4,6,2'])
errs['4,6,0']-lower
errs['4,6,0']-upper

# Path model
so_pls_pm <- sopls_pm(data_block_train[1:3], 
                      data_block_train[['Y']], 
                      ncomp=c(6,6,6),
                      sel.comp = c(4,6,2),
                      k=100,
                      B=5, 
                      computeAdditional = TRUE)

so_pls_pm

r_i <- rnorm(100, mean = 62.33, sd = 2.79)/rnorm(100, mean = 21.97, sd = 2.32)
r_ii <- rnorm(100, mean = 59.51+3, sd = 2.49)/rnorm(100, mean = 15.32-3, sd = 2.82)

# Log transform
lri <- log(r_i)
lrj <- log(r_ii)

15.32-3+59.51+3

17.78-3+61.48+3

61.48+3

# Welch t-test for difference in log means
wt <- t.test(lri, lrj, var.equal = FALSE, conf.level = 0.95)

wt
# Ratio-of-ratios = exp(diff in log means)
delta_mean_log <- mean(lri) - mean(lrj)
ratio_of_ratios <- exp(delta_mean_log)
ci_ratio_of_ratios <- exp(wt$conf.int)  # back-transform the CI

# Per-case geometric means and CIs (on log scale, back-transformed)
n_i <- length(lri); n_ii <- length(lrj)
se_i  <- sd(lri) / sqrt(n_i)
se_ii <- sd(lrj) / sqrt(n_ii)
tcrit_i  <- qt(0.5 + 0.95/2, df = n_i - 1)
tcrit_ii <- qt(0.5 + 0.95/2, df = n_ii - 1)

geom_mean_i <- exp(mean(lri))
geom_mean_ii <- exp(mean(lrj))
ci_i  <- exp(mean(lri)  + c(-1, 1) * tcrit_i  * se_i)
ci_ii <- exp(mean(lrj) + c(-1, 1) * tcrit_ii * se_ii)

# R2 and Q2
ss_res <- sum((data_block_train$Y - fits)^2)  # Residual sum of squares
ss_tot <- sum((data_block_train$Y - mean(data_block_train$Y))^2)  # Total sum of squares
so_r2 <- 1 - (ss_res / ss_tot)
so_q2 <- so_pls$validation$expl_var["4,6,2"]

so_pls$validation$expl_var["4,6,0"]*100

# Prepare the data
blocks <- c("None", "X1", "X1M2", "X1M2X2")
variance <- c(0, 3.35, 3.35 + 80.19, 3.35 + 80.19 + 6.55)  # Cumulative variance
uncertainty <- c(0, 4.35, sqrt(4.35^2 + 1.42^2), sqrt(4.35^2 + 1.42^2 + 1.43^2))  # Combined uncertainty

# Create data frame (keep "None" in the x-axis levels)
plot_data <- data.frame(
  Block = factor(blocks, levels = blocks),
  Variance = variance,
  Uncertainty = uncertainty
)

# Subset used only for geoms (drops the 0/None point from plotting)
plot_data_nonzero <- subset(plot_data, Block != "None")

# Create the plot (axes still based on full data; geoms use nonzero subset)
p_variance <- ggplot(plot_data, aes(x = Block, y = Variance)) +
  geom_line(data = plot_data_nonzero, aes(group = 1), linetype = "dashed", size = 0.8, color = "black") +
  geom_point(data = plot_data_nonzero, size = 4, color = "black", fill = "grey60", shape = 21, stroke = 0.5) +
  geom_errorbar(
    data = plot_data_nonzero,
    aes(ymin = Variance - Uncertainty, ymax = Variance + Uncertainty),
    width = 0.2, size = 0.6
  ) +
  geom_text(
    data = plot_data_nonzero,
    aes(label = paste0(round(Variance, 1), "%")),
    vjust = -1.5, size = 4
  ) +
  labs(x = "Blocks", y = "Explained variance [%]") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 10),
    axis.text.x = element_text(angle = 0),
    title = element_text(size = 14),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_blank()
  ) +
  ylim(0, 100)

p_variance
ggsave("cont_var.svg", plot = p_variance, width = 3, height = 4, units = "in", dpi = 300)

# Score and loading matrix for block 1
score_matrix_1 <- scores(so_pls, block = 1, comps = 1:2, labels = "names")
score_matrix_2 <- scores(so_pls, block = 2, ncomp=c(3), comps = 1:2, labels = "names")
score_matrix_3 <- scores(so_pls, block = 3, ncomp=c(3,3), comps = 1:2, labels = "names")

# Prepare the data
colors <-  colorRampPalette(c("pink", "darkblue"))(10)[cut(data_block_train$Y, breaks = 10)]
high_y_threshold <- quantile(data_block_train$Y, 0.85)
high_y_indices <- which(data_block_train$Y >= high_y_threshold)

# Create data frames for each plot
df1 <- data.frame(
  PC1 = score_matrix_1[,1],
  PC2 = score_matrix_1[,2],
  Y = data_block_train$Y,
  High_Y = 1:nrow(score_matrix_1) %in% high_y_indices
)

df2 <- data.frame(
  PC1 = score_matrix_2[,1],
  PC2 = score_matrix_2[,2],
  Y = data_block_train$Y,
  High_Y = 1:nrow(score_matrix_2) %in% high_y_indices
)

df3 <- data.frame(
  PC1 = score_matrix_3[,1],
  PC2 = score_matrix_3[,2],
  Y = data_block_train$Y,
  High_Y = 1:nrow(score_matrix_3) %in% high_y_indices
)

# Create the plots
p1 <- ggplot(df1, aes(x = PC1, y = PC2)) +
  geom_hline(yintercept = 0, color = "lightgray", size = 0.5) +
  geom_vline(xintercept = 0, color = "lightgray", size = 0.5) +
  geom_point(aes(color = Y), size = 2) +
  geom_point(data = df1[df1$High_Y, ], aes(x = PC1, y = PC2), 
             color = "black", fill = NA, size = 5, shape = 1, stroke = 1.5) +
  scale_color_gradientn(colors = c("pink", "darkblue"), 
                        name = "Purity", 
                        breaks = c(min(df1$Y), max(df1$Y)),
                        labels = c("Low", "High")) +
  xlim(-0.2, 0.2) +
  ylim(-0.2, 0.2) +
  labs(x = "LV{1,0,0}", y = "LV{2,0,0}") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 12),
    legend.position = "right",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_blank()
  )

p2 <- ggplot(df2, aes(x = PC1, y = PC2)) +
  geom_hline(yintercept = 0, color = "lightgray", size = 0.5) +
  geom_vline(xintercept = 0, color = "lightgray", size = 0.5) +
  geom_point(aes(color = Y), size = 2) +
  geom_point(data = df2[df2$High_Y, ], aes(x = PC1, y = PC2), 
             color = "black", fill = NA, size = 5, shape = 1, stroke = 1.5) +
  scale_color_gradientn(colors = c("pink", "darkblue"), 
                        name = "Purity", 
                        breaks = c(min(df1$Y), max(df1$Y)),
                        labels = c("Low", "High")) +
  xlim(-0.2, 0.2) +
  ylim(-0.2, 0.2) +
  labs(x = "LV{3,1,0}", y = "LV{3,2,0}") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 12),
    legend.position = "right",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_blank()
  )

p3 <- ggplot(df3, aes(x = PC1, y = PC2)) +
  geom_hline(yintercept = 0, color = "lightgray", size = 0.5) +
  geom_vline(xintercept = 0, color = "lightgray", size = 0.5) +
  geom_point(aes(color = Y), size = 2) +
  geom_point(data = df3[df3$High_Y, ], aes(x = PC1, y = PC2), 
             color = "black", fill = NA, size = 5, shape = 1, stroke = 1.5) +
  scale_color_gradientn(colors = c("pink", "darkblue"), 
                        name = "Purity", 
                        breaks = c(min(df1$Y), max(df1$Y)),
                        labels = c("Low", "High")) +
  xlim(-0.2, 0.2) +
  ylim(-0.2, 0.2) +
  labs(x = "LV{3,3,1}", y = "LV{3,3,2}") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 12),
    legend.position = "right",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_blank()
  )

p2
ggsave("scores_1.svg", plot = p1, width = 4, height = 3, units = "in", dpi = 300)
ggsave("scores_2.svg", plot = p2, width = 4, height = 3, units = "in", dpi = 300)
ggsave("scores_3.svg", plot = p3, width = 4, height = 3, units = "in", dpi = 300)

# Loadings for second block 
loading_matrix_2 <- loadings(so_pls, block = 2, ncomp=c(3), comps = 1:2, labels = "names")

# Extract loading values and create data frame
loading_values <- loading_matrix_2[,1]
variable_names <- names(loading_values)

# Extract prefixes (everything before the first underscore)
prefixes <- gsub("_.*", "", variable_names)

# Create data frame
df_loadings <- data.frame(
  Variable = factor(variable_names, levels = variable_names),
  Loading = loading_values,
  Prefix = factor(prefixes)
)

# Create the bar plot with colors by prefix
p_loadings <- ggplot(df_loadings, aes(x = Variable, y = Loading, fill = Prefix)) +
  geom_hline(yintercept = 0, color = "lightgray", size = 0.5) +
  geom_bar(stat = "identity", alpha = 0.8, width = 0.7) +
  scale_fill_brewer(type = "qual", palette = "Set3", name = "Variable\ngroup") +
  labs(x = "Variables", y = "Loading LV{3,1,0}") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text.y = element_text(size = 12),
    axis.text.x = element_text(size = 4, angle = 90, hjust = 1, vjust = 0.5),
    legend.text = element_text(size = 10),
    legend.title = element_text(size = 10),
    legend.position = "right",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_blank()
  )

p_loadings
# Display the plot
ggsave("loadings_2.svg", plot = p_loadings, width = 4, height = 4, units = "in", dpi = 300)

# Run SMBPLS ######################################################################################################

# SMB-PLS Prediction
seqmbsp <- seqmbpls_single_prediction(
  list(data_block_train$X1, data_block_train$M2, data_block_train$X2), 
  list(data_block_train$X1, data_block_train$M2, data_block_train$X2),
  data_block_train$Y, c(4,6,2), max_comps=18)

# Initialize storage for R² values
r2_by_component <- numeric()
component_names <- character()

# Get the component names from the prediction array
all_components <- dimnames(seqmbsp$Ypred)[[3]]

# Loop over each component
for (i in 1:length(all_components)) {
  # Extract fitted values for this component
  fits <- seqmbsp$Ypred[, , i]
  
  # Calculate R² using sum of squares
  ss_res <- sum((data_block_train$Y - fits)^2)  # Residual sum of squares
  ss_tot <- sum((data_block_train$Y - mean(data_block_train$Y))^2)  # Total sum of squares
  r2_component <- 1 - (ss_res / ss_tot)
  
  # Store results
  r2_by_component[i] <- r2_component
  component_names[i] <- all_components[i]
  
  # Print results for this component
  cat("Component:", all_components[i], "- R²:", round(r2_component, 4), "\n")
}

# Create summary data frame
r2_summary <- data.frame(
  Component = component_names,
  R2 = r2_by_component,
  stringsAsFactors = FALSE
)

# Optional: Also calculate incremental R² (how much each component adds)
r2_incremental <- numeric(length(r2_by_component))
r2_incremental[1] <- r2_by_component[1]  # First component's incremental = total
for (i in 2:length(r2_by_component)) {
  r2_incremental[i] <- r2_by_component[i] - r2_by_component[i-1]
}

# Enhanced summary with incremental R²
r2_detailed_summary <- data.frame(
  Component = component_names,
  Cumulative_R2 = r2_by_component,
  Incremental_R2 = r2_incremental,
  stringsAsFactors = FALSE
)

# BIP 
B <- 3
denominator <- sum(r2_detailed_summary$Incremental_R2[-1])

# Block 1
numerator_sum <- 0
for (a in 1:4) {
  weights <- seqmbsp$w_T[[a + 1]]
  print(weights)
  w_squared <- weights[1]^2
  numerator_sum <- numerator_sum + (r2_detailed_summary$Incremental_R2[a+1] * w_squared)
}
print(sqrt(B * numerator_sum / denominator))
bip1 <- sqrt(B * numerator_sum / denominator)

# Block 2
numerator_sum <- 0
for (a in 5:10) {
  weights <- seqmbsp$w_T[[a + 1]]
  print(weights)
  w_squared <- weights[2]^2
  numerator_sum <- numerator_sum + (r2_detailed_summary$Incremental_R2[a+1] * w_squared)
}
print(sqrt(B * numerator_sum / denominator))
bip2 <- sqrt(B * numerator_sum / denominator)

# Block 3
numerator_sum <- 0
for (a in 11:12) {
  weights <- seqmbsp$w_T[[a + 1]]
  print(weights)
  w_squared <- weights[3]^2
  numerator_sum <- numerator_sum + (r2_detailed_summary$Incremental_R2[a+1] * w_squared)
}
print(sqrt(B * numerator_sum / denominator))
bip3 <- sqrt(B * numerator_sum / denominator)

smb_bip <- c(bip1, bip2, bip3)

# Metrics 
smb_r2 <- r2_detailed_summary$Cumulative_R2
smb_q2 <- so_q2

# Run MBPLS #######################################################################################################

# Fit model 
ncomp <- 11
mb <- multiblock::mbpls(X=data_block_train[c('X1','M2','X2')], Y=data_block_train[['Y']], ncomp=ncomp,
            max_comps=11, validation="CV", segments=10)

# Get super weights 
super_weights <- mb$superWeights

# Get R2 
r2_by_component <- numeric()
for (i in 1:ncomp) {
  # Extract fitted values for this component
  fits <- mb$fitted.values[, , i]
  
  # Calculate R² using sum of squares
  ss_res <- sum((data_block_train$Y - fits)^2)  # Residual sum of squares
  ss_tot <- sum((data_block_train$Y - mean(data_block_train$Y))^2)  # Total sum of squares
  r2_component <- 1 - (ss_res / ss_tot)
  
  # Store results
  r2_by_component[i] <- r2_component
}

# Optional: Also calculate incremental R² (how much each component adds)
r2_incremental <- numeric(length(r2_by_component))
r2_incremental[1] <- r2_by_component[1]  # First component's incremental = total
for (i in 2:length(r2_by_component)) {
  r2_incremental[i] <- r2_by_component[i] - r2_by_component[i-1]
}

# Enhanced summary with incremental R²
r2_detailed_summary <- data.frame(
  Cumulative_R2 = r2_by_component,
  Incremental_R2 = r2_incremental,
  stringsAsFactors = FALSE
)

B <- 3 
A <- ncomp
bip_values <- numeric(B)
blocks <- c('X1','M2','X2')
names(bip_values) <- blocks

for(i in 1:B) {
  block_name <- blocks[i]
  
  # Calculate numerator: sum of R²(a) * w²T,b(a) for all components
  numerator <- sum(r2_incremental * (super_weights[i, ]^2))
  
  # Calculate denominator: sum of R²(a) for all components
  denominator <- sum(r2_incremental)
  
  # BIP formula
  bip_values[i] <- sqrt(B * numerator / denominator)
}

mb_bip <- bip_values

mb_r2 <- r2_detailed_summary$Cumulative_R2[ncomp]
mb_q2 <- multiblock::R2(mb, 'CV')
mb_q2 <- mb_q2$val[ncomp+1]

# BIP bar plot ####################################################################################################

# Prepare the data
methods <- c("SMB-PLS", "MB-PLS")
blocks <- c("X1", "M2", "X2")

# Create data frame for ggplot
plot_data <- data.frame(
  Block = factor(rep(blocks, each = 2), levels = c("X1", "M2", "X2")),  # Set block order
  Method = factor(rep(methods, 3), levels = c("SMB-PLS", "MB-PLS")),  # Set method order
  Value = c(smb_bip[1], mb_bip[1], smb_bip[2], mb_bip[2], smb_bip[3], mb_bip[3])
)

# Create the barplot
p_block_importance <- ggplot(plot_data, aes(x = Block, y = Value, fill = Method)) +
  geom_bar(stat = "identity", position = "dodge", color = "black", size = 0.3, alpha = 0.8) +
  scale_fill_manual(values = c("SMB-PLS" = "black", "MB-PLS" = "grey60")) +
  labs(
    x = "Blocks",
    y = "Block importance",
    fill = "Method"
  ) +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.position = "bottom",
    legend.direction = "vertical",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_blank()
  ) +
  scale_y_continuous(limits = c(0.0, 1.2), breaks = seq(0.0, 1.2, 0.2)) +
  geom_text(aes(label = round(Value, 2)), 
            position = position_dodge(width = 0.9), 
            vjust = -0.3, size = 4)

p_block_importance
ggsave("block_importance.svg", plot = p_block_importance, width = 3, height = 4.5, units = "in", dpi = 300)

# Performance bar plot ############################################################################################

# Prepare the data
methods <- c("SO-PLS", "SMB-PLS", "MB-PLS")
r2_values <- c(so_r2, smb_r2, mb_r2)
q2_values <- c(so_q2, smb_q2, mb_q2)

# Create data frame for ggplot (R² first, then Q²)
plot_data <- data.frame(
  Method = factor(rep(methods, 2), levels = c("SO-PLS", "SMB-PLS", "MB-PLS")),  # Set method order
  Metric = factor(rep(c("R²", "Q²"), each = 3), levels = c("R²", "Q²")),  # Set metric order
  Value = c(r2_values*100, q2_values*100)
)

# Create the barplot
p_comparison <- ggplot(plot_data, aes(x = Method, y = Value, fill = Metric)) +
  geom_bar(stat = "identity", position = "dodge", color = "black", size = 0.3, alpha = 0.8) +
  scale_fill_manual(values = c("R²" = "black", "Q²" = "grey60")) +
  labs(
    x = "Method",
    y = "Explained variance [%]",
    fill = "Metric"
  ) +
  ylim(0, 100) +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.position = "bottom",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_blank()
  ) +
  geom_text(aes(label = paste0(round(Value, 2), "%")), 
            position = position_dodge(width = 0.9), 
            vjust = -0.3, size = 4)

p_comparison
ggsave("R2_Q2.svg", plot = p_comparison, width = 5, height = 7, units = "in", dpi = 300)

###################################################################################################################
# On-line fit 
###################################################################################################################

# Select "normal" batches for prediction 
norm_indices <- which(data_block_test$M2[,'T2'] <= 370)
extra_indices <- which(data_block_test$M2[,'T2'] > 370)
data_block_norm <- lapply(data_block_test, function(x) x[norm_indices, ])
data_block_extra <- lapply(data_block_test, function(x) x[extra_indices, ])

create_test_sets_and_predict <- function(data_block, data_block_test, indices, 
                                         test_type = "norm", threshold = 370,
                                         models = list(), n_timepoints = 7) {
  
  # Create test set based on type
  if (test_type == "norm") {
    test_indices <- which(data_block_test$M2[,'T2'] <= threshold)
    cat("Using 'normal' test set with T2 <=", threshold, "\n")
  } else if (test_type == "extra") {
    test_indices <- which(data_block_test$M2[,'T2'] > threshold)
    cat("Using 'extra' test set with T2 >", threshold, "\n")
  } else if (test_type == "all") {
    test_indices <-  1:nrow(data_block_test$M2)
    cat("Using all test data\n")
  } else {
    stop("test_type must be 'norm', 'extra', or 'all'")
  }
  
  # Filter test data
  data_block_filtered <- lapply(data_block_test, function(x) x[test_indices, ])
  
  # Extract training data (everything not in indices)
  og_data <- lapply(data_block, function(x) x[-indices, ])
  og_X1 <- og_data$X1
  og_M2 <- og_data$M2
  og_X2 <- og_data$X2
  og_Y <- as.matrix(og_data$Y)
  colnames(og_Y) <- 'E_pur'
  
  # Prepare test Y
  new_Y <- as.matrix(data_block_filtered$Y)
  colnames(new_Y) <- 'E_pur'
  
  # Create preprocessing objects from training data
  preproc_X1 <- preProcess(og_X1, method = c("center", "scale"))
  preproc_M2 <- preProcess(og_M2, method = c("center", "scale"))
  preproc_X2 <- preProcess(og_X2, method = c("center", "scale"))
  preproc_Y <- preProcess(og_Y, method = c("center", "scale"))
  
  # Apply to training data
  train_scaled_X1 <- predict(preproc_X1, og_X1)
  train_scaled_M2 <- predict(preproc_M2, og_M2)
  train_scaled_X2 <- predict(preproc_X2, og_X2)
  train_scaled_Y <- predict(preproc_Y, og_Y)
  
  # Apply SAME preprocessing to filtered test data
  new_scaled_X1 <- predict(preproc_X1, data_block_filtered$X1)
  new_scaled_M2 <- predict(preproc_M2, data_block_filtered$M2)
  new_scaled_X2 <- predict(preproc_X2, data_block_filtered$X2)
  new_scaled_Y <- predict(preproc_Y, new_Y)
  
  # Create data structures for different model types
  scaled_list <- list(X1=new_scaled_X1, M2=new_scaled_M2, X2=new_scaled_X2, Y=new_scaled_Y)
  
  return(list(
    test_type = test_type,
    test_indices = test_indices,
    n_observations = length(test_indices),
    data_block_filtered = data_block_filtered,
    scaled_list = scaled_list,
    data_block_train = data_block_train,
    preprocessing = list(
      preproc_X1 = preproc_X1,
      preproc_M2 = preproc_M2, 
      preproc_X2 = preproc_X2,
      preproc_Y = preproc_Y
    )
  ))
}

# Updated iterative prediction function (fixed some issues)
iterative_prediction_with_r2 <- function(model, data_input, ncomp = c(1,6,6), 
                                         n_timepoints=5, model_type = "so_pls", max_comps = 20) {
  
  var_groups <- c("A", "B", "C", "D", "E", "F")
  results <- list()
  predictions <- list()
  r2_values <- numeric(n_timepoints) 
  X2_working <- data_input$X2
   
  for (i in 1:n_timepoints) {
    for (group in var_groups) {
      for (t in 1:n_timepoints) {
        col_name <- paste0(group, "_", t)
        col_name_fit <- paste0(group, "_fit_", t)
        
        if (t > i && col_name_fit %in% colnames(data_input$M2)) {
          X2_working[, col_name] <- data_input$M2[, col_name_fit]
        }
        else if (t <= i) {
          X2_working[, col_name] <- data_input$X2[, col_name]
        }
      }
    }

    data_block_current <- data_input
    data_block_current$X2 <- X2_working

    # Make prediction based on model type
    if (model_type == "so_pls") {
      pred <- multiblock:::sopls_single_prediction(
        list(data_block_train$X1, data_block_train$M2, data_block_train$X2), 
        list(data_block_current$X1, data_block_current$M2, data_block_current$X2), 
        data_block_train$Y, ncomp, max_comps=max_comps
      )
    } else if (model_type == "mb") {
      # Helper function to normalize and concatenate blocks
      normalize_and_concat <- function(data_blocks) {
        X_normalized <- cbind(
          data_blocks$X1 / sqrt(ncol(data_blocks$X1)),
          data_blocks$M2 / sqrt(ncol(data_blocks$M2)),
          data_blocks$X2 / sqrt(ncol(data_blocks$X2))
        )
        return(list(X = X_normalized, Y = data_blocks$Y))
      }

      # Prepare training and test data
      concat_data <- normalize_and_concat(data_block_train)
      new_concat_data <- normalize_and_concat(data_block_current)

      # Fit model and predict
      concat_pls <- pls::plsr(Y ~ X, ncomp = ncomp, data = concat_data)
      pred <- predict(concat_pls, newdata = new_concat_data, ncomp = ncomp)
    } else if (model_type == "smbpls") {
      pred <- multiblock:::sopls_single_prediction(
        list(data_block_train$X1, data_block_train$M2, data_block_train$X2), 
        list(data_block_current$X1, data_block_current$M2, data_block_current$X2), 
        data_block_train$Y, ncomp, max_comps=max_comps
      )
    } else {
      stop("Unsupported model_type. Use 'so_pls', 'mb', or 'smbpls'")
    }

    if (!is.null(data_input$Y)) {
      true_values <- data_input$Y
      
      # Extract predicted values based on model type
      if (model_type %in% c("so_pls", "smbpls")) {
        ncomp_string <- paste(ncomp, collapse = ",")
        predicted_values <- pred$Ypred[,, ncomp_string]
      } else if (model_type == "mb") {
        predicted_values <- pred[,,1]  
      }
      
      ss_res <- sum((predicted_values - true_values)^2)
      ss_tot <- sum((true_values - mean(true_values))^2)
      r2_values[i] <- sqrt(mean((predicted_values - true_values)^2)) # 1 - (ss_res / ss_tot) 
    } 
    
    results[[i]] <- list(
      iteration = i,
      timepoint = i,
      prediction = pred,
      r2 = r2_values[i],
      X2_used = X2_working
    )
    
    predictions[[i]] <- pred
    
    cat("  R² for iteration", i, ":", r2_values[i], "\n")
    cat("  Prediction completed for iteration", i, "\n")
  }
  
  return(list(
    results = results,
    predictions = predictions,
    r2_values = r2_values,
    final_X2 = X2_working
  ))
}

# Training on decision point data
var_groups <- c("A", "B", "C", "D", "E", "F")
X2_working <- data_block_train$X2
for (group in var_groups) {
  for (t in 1:7) {
    col_name <- paste0(group, "_", t)
    col_name_fit <- paste0(group, "_fit_", t)
    
    if (t > 1 && col_name_fit %in% colnames(data_block_train$M2)) {
      X2_working[, col_name] <- data_block_train$M2[, col_name_fit]
    }
    else if (t <= 1) {
      X2_working[, col_name] <- data_block_train$X2[, col_name]
    }
  }
}

so_pls_test <- sopls(data_block_train$Y ~ data_block_train$X1 + data_block_train$M2 + X2_working, 
                     data = data_block_train, 
                     ncomp=c(5,5,5), 
                     max_comps=18, 
                     validation="LOO", 
                     segments=100)
  
maageSeq(so_pls_test, c(2,2,5), expl_var = FALSE)

# R2 and Q2
fits <- so_pls_test$fitted[,,"2,2,5"]
ss_res <- sum((data_block_train$Y - fits)^2)  # Residual sum of squares
ss_tot <- sum((data_block_train$Y - mean(data_block_train$Y))^2)  # Total sum of squares
so_r2 <- 1 - (ss_res / ss_tot)
so_q2 <- so_pls_test$validation$expl_var["2,2,5"]

# Fit model 
ncomp <- 10
mb <- multiblock::mbpls(X=list(data_block_train$X1,
                               data_block_train$M2,
                               X2_working), Y=data_block_train[['Y']], ncomp=ncomp,
            max_comps=11, validation="CV", segments=10)

ss_res <- sum((data_block_train$Y - mb$fitted.values[, , ncomp])^2)  # Residual sum of squares
ss_tot <- sum((data_block_train$Y - mean(data_block_train$Y))^2)  # Total sum of squares
mb_r2 <- 1 - (ss_res / ss_tot)
mb_q2 <- multiblock::R2(mb, 'CV')
mb_q2 <- mb_q2$val[ncomp+1]

# Run with normal test set
results_norm <- create_test_sets_and_predict(
  data_block = data_block,
  data_block_test = data_block_test, 
  indices = indices,
  test_type = "norm",
  threshold = 370,
  models = models_list,
  n_timepoints = 7
)

iterative_results_so_norm <- iterative_prediction_with_r2(so_pls, 
                                                     results_norm$scaled_list, 
                                                     ncomp = c(2,2,5), 
                                                     n_timepoints = 7, 
                                                     model_type = "so_pls")

iterative_results_mb_norm <- iterative_prediction_with_r2(mb, 
                                                     results_norm$scaled_list, 
                                                     ncomp = 10, 
                                                     n_timepoints = 7, 
                                                     model_type = "mb")

iterative_results_smb_norm <- iterative_prediction_with_r2(so_pls, 
                                                      results_norm$scaled_list, 
                                                      ncomp = c(2,2,5), 
                                                      n_timepoints = 7, 
                                                      model_type = "so_pls")
# Run with normal test set
results_extra <- create_test_sets_and_predict(
  data_block = data_block,
  data_block_test = data_block_test, 
  indices = indices,
  test_type = "extra",
  threshold = 370,
  models = models_list,
  n_timepoints = 7
)

iterative_results_so_extra <- iterative_prediction_with_r2(so_pls, 
                                                     results_extra$scaled_list, 
                                                     ncomp = c(2,2,5), 
                                                     n_timepoints = 7, 
                                                     model_type = "so_pls")

iterative_results_mb_extra <- iterative_prediction_with_r2(mb, 
                                                     results_extra$scaled_list, 
                                                     ncomp = 10,
                                                     n_timepoints = 7, 
                                                     model_type = "mb")

iterative_results_smb_extra <- iterative_prediction_with_r2(so_pls, 
                                                      results_extra$scaled_list, 
                                                      ncomp = c(2,2,5), 
                                                      n_timepoints = 7, 
                                                      model_type = "so_pls")

# Create data frame with your results including SO model
plot_data <- data.frame(
  timepoints = rep(1:7, 6),  # Now 6 combinations (3 models × 2 test sets)
  r2_values = c(
    iterative_results_mb_norm$r2_values,
    iterative_results_mb_extra$r2_values,
    iterative_results_smb_norm$r2_values,
    iterative_results_smb_extra$r2_values,
    iterative_results_so_norm$r2_values,
    iterative_results_so_extra$r2_values
  ),
  model = rep(c("MB", "MB", "SMB", "SMB", "SO", "SO"), each = 7),
  test_set = rep(c("Normal", "Extra", "Normal", "Extra", "Normal", "Extra"), each = 7)
)

p <- ggplot(plot_data, aes(x = timepoints, y = r2_values,
                           color = model, shape = model, linetype = test_set)) +
  geom_line(aes(size = model), alpha = 0.8) +
  geom_point(size = 2.5, alpha = 0.9) +
  scale_x_continuous(breaks = 1:7, labels = 1:7) +
  scale_y_continuous(limits = c(0.2, 0.7), breaks = seq(0.2, 0.7, 0.1)) +
  scale_color_manual(
    values = c("MB" = "#0072B2", "SMB" = "#009E73", "SO" = "#D55E00"),
    labels = c("MB" = "MB-PLS", "SMB" = "SMB-PLS", "SO" = "SO-PLS"),
    breaks = c("MB", "SMB", "SO"),
    name = "Method"
  ) +
  scale_shape_manual(
    values = c("MB" = 16, "SMB" = 17, "SO" = 15),  # circle, triangle, square
    labels = c("MB" = "MB-PLS", "SMB" = "SMB-PLS", "SO" = "SO-PLS"),
    breaks = c("MB", "SMB", "SO"),
    name = "Method"
  ) +
  scale_linetype_manual(
    values = c("Normal" = "solid", "Extra" = "dotted"),
    guide = "none"  # Remove the temperature legend
  ) +
  scale_size_manual(
    values = c("MB" = 0.7, "SMB" = 0.9, "SO" = 0.7),
    guide = "none"
  ) +
  labs(x = "Decision point", y = "RMSEP") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.position = "bottom",
    legend.box = "vertical",  # Stack legends vertically
    legend.margin = margin(t = 15),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_blank(),
    legend.key.width = unit(1.5, "cm"),
    legend.spacing.y = unit(0.3, "cm")
  ) +
  guides(
    # Merge color and shape legends, stack them vertically
    color = guide_legend(
      title = "Method",
      title.position = "top",
      title.hjust = 0.5,
      ncol = 1,  # Stack vertically
      order = 1,
      override.aes = list(
        linetype = "solid",
        linewidth = 0.8,
        shape = c(16, 17, 15)  # ensure correct shapes in the merged legend
      )
    ),
    shape = guide_legend(order = 1)
  )

# Keep only MB and SO; drop SMB entirely
plot_data_mb_so <- subset(plot_data, model %in% c("MB", "SO"))

p <- ggplot(
  plot_data_mb_so,
  aes(x = timepoints, y = r2_values, color = model, shape = model, linetype = test_set)
) +
  geom_line(aes(size = model), alpha = 0.8) +
  geom_point(size = 2.5, alpha = 0.9) +
  scale_x_continuous(breaks = 1:7, labels = 1:7) +
  scale_y_continuous(limits = c(0.2, 0.7), breaks = seq(0.2, 0.7, 0.1)) +
  scale_color_manual(
    values = c("MB" = "#0072B2", "SO" = "#D55E00"),
    labels = c("MB" = "MB-PLS", "SO" = "SO-/SMB-PLS"),
    breaks = c("MB", "SO"),
    name = "Method"
  ) +
  scale_shape_manual(
    values = c("MB" = 16, "SO" = 15),  # circle, square
    labels = c("MB" = "MB-PLS", "SO" = "SO-/SMB-PLS"),
    breaks = c("MB", "SO"),
    name = "Method"
  ) +
  scale_linetype_manual(
    values = c("Normal" = "solid", "Extra" = "dotted"),
    guide = "none"
  ) +
  scale_size_manual(
    values = c("MB" = 0.7, "SO" = 0.7),
    guide = "none"
  ) +
  labs(x = "Decision point", y = "RMSEP") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.position = "bottom",
    legend.box = "vertical",
    legend.margin = ggplot2::margin(t = 15),  # use ggplot2:: to avoid masking
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_blank(),
    legend.key.width = grid::unit(1.5, "cm"),
    legend.spacing.y = grid::unit(0.3, "cm")
  ) +
  guides(
    color = guide_legend(
      title = "Method",
      title.position = "top",
      title.hjust = 0.5,
      ncol = 1,
      order = 1,
      override.aes = list(
        linetype = "solid",
        linewidth = 0.8,
        shape = c(16, 15)  # MB, SO
      )
    ),
    shape = guide_legend(order = 1)
  )

ggsave("predictions.svg", plot = p, width = 3, height = 5, units = "in", dpi = 300)
