# =====================================================================
# Appendix B: R code for the paper helicopter project (INE3013)
# All data are written into the code, so each block runs on its own
# (R, RStudio or webR: https://webr.r-wasm.org/latest/).
# Figure style: navy and red.
# =====================================================================
navy <- "navy"; red <- "red3"; light <- "#DCE1EE"

# ---------------------------------------------------------------------
# Section 3: Measurement system check (pre-test)
# ---------------------------------------------------------------------
timer1 <- c(1.89, 1.64, 1.82, 1.79, 1.91, 1.76, 1.83, 1.99, 1.79, 1.81)
timer2 <- c(1.91, 1.71, 1.76, 1.63, 1.86, 1.91, 1.91, 1.86, 1.91, 1.93)
flight <- 1:10
d <- timer1 - timer2

pre <- data.frame(Flight = flight, Timer1 = timer1, Timer2 = timer2,
                  Diff = round(d, 2), AbsDiff = round(abs(d), 2))
print(pre)
mean_abs_diff <- mean(abs(d))
cat("\nMean |difference|        =", round(mean_abs_diff, 3), "s\n")
cat("Mean difference (T1 - T2) =", round(mean(d), 3), "s\n")
cat("SD of differences         =", round(sd(d), 3), "s\n")
cat("Max |difference|          =", max(abs(d)), "s\n")
cat("Criterion (<= 0.1 s)      :", ifelse(mean_abs_diff <= 0.1, "PASS", "FAIL"), "\n\n")
t.test(timer1, timer2, paired = TRUE)      # systematic bias between timers?
s_meas <- sd(d) / sqrt(2)                  # timing error of a single reading
cat(sprintf("Timing error of one reading: s_meas = %.3f s\n", s_meas))

# Figure 3
plot(flight, timer1, type = "b", pch = 15, col = navy, lwd = 2,
     ylim = c(1.55, 2.05), xaxt = "n",
     xlab = "Flight", ylab = "Flight time (s)",
     main = "Pre-test: two timers on the same 10 flights")
axis(1, at = flight)
lines(flight, timer2, type = "b", pch = 17, col = red, lwd = 2, lty = 2)
legend("bottomright", legend = c("Timer 1", "Timer 2"), bty = "n",
       col = c(navy, red), pch = c(15, 17), lty = c(1, 2), lwd = 2)

# ---------------------------------------------------------------------
# Section 4: Phase 1 - Baseline SPC
# Final measurements (P1-14 corrected, P1-15 rebuilt)
# ---------------------------------------------------------------------
LSL <- 1.50                                   # team-defined LSL (s)
A2 <- 1.023; D3 <- 0; D4 <- 2.574; d2 <- 1.693  # constants for n = 3

p1 <- matrix(c(
  1.79, 1.56, 1.54,   1.54, 1.59, 1.54,   1.54, 1.59, 1.54,   1.53, 1.64, 1.54,
  1.66, 2.09, 1.63,   1.48, 1.70, 1.60,   2.00, 1.91, 1.56,   1.48, 1.87, 2.01,
  2.11, 1.85, 1.93,   1.74, 1.76, 1.98,   2.01, 1.99, 1.86,   1.78, 1.84, 2.02,
  1.53, 1.59, 1.81,   1.68, 1.88, 1.76,   1.83, 1.84, 1.78,   2.06, 1.64, 1.79,
  1.91, 1.73, 1.88,   1.78, 1.81, 1.88,   1.76, 1.61, 1.76,   1.96, 1.77, 1.83),
  ncol = 3, byrow = TRUE)
id <- sprintf("P1-%02d", 1:20)

xbar <- rowMeans(p1)
R    <- apply(p1, 1, max) - apply(p1, 1, min)
print(data.frame(Heli = id, Drop1 = p1[,1], Drop2 = p1[,2], Drop3 = p1[,3],
                 Xbar = round(xbar, 3), R = round(R, 2)))

Xbb <- mean(xbar); Rbar <- mean(R)
UCLx <- Xbb + A2 * Rbar; LCLx <- Xbb - A2 * Rbar
UCLr <- D4 * Rbar;       LCLr <- D3 * Rbar

out_x <- which(xbar > UCLx | xbar < LCLx)
out_r <- which(R > UCLr | R < LCLr)
run_same_side <- function(x, cl) { s <- sign(x - cl); max(rle(s)$lengths) }
run_trend <- function(x) { r <- rle(sign(diff(x))); max(r$lengths) + 1 }

sigma_hat <- Rbar / d2
Cpk <- (Xbb - LSL) / (3 * sigma_hat)
s_xbar <- sd(xbar)

cat("\n===== Phase 1 summary =====\n")
cat(sprintf("X-double-bar = %.4f s | R-bar = %.4f s\n", Xbb, Rbar))
cat(sprintf("X-bar chart: LCL = %.4f  CL = %.4f  UCL = %.4f\n", LCLx, Xbb, UCLx))
cat(sprintf("R chart:     LCL = %.4f  CL = %.4f  UCL = %.4f\n", LCLr, Rbar, UCLr))
cat("X-bar points outside limits:", ifelse(length(out_x) == 0, "none", paste(id[out_x], collapse = ", ")), "\n")
cat("R points outside limits:    ", ifelse(length(out_r) == 0, "none", paste(id[out_r], collapse = ", ")), "\n")
cat("Longest run on one side (X-bar):", run_same_side(xbar, Xbb), "(signal if >= 7)\n")
cat("Longest run on one side (R):    ", run_same_side(R, Rbar), "(signal if >= 7)\n")
cat("Longest trend (X-bar):", run_trend(xbar), "points (signal if >= 6)\n")
cat(sprintf("sigma-hat = %.4f s | Cpk (LSL = %.2f) = %.3f\n", sigma_hat, LSL, Cpk))
cat(sprintf("Drops below LSL: %.1f%%\n", mean(p1 < LSL) * 100))
cat(sprintf("Noise estimate for DOE: s(X-bar) = %.4f s\n", s_xbar))

# Sensitivity check: Phase 1 with the original P1-14 and P1-15 readings (Appendix A)
p1_orig <- p1; p1_orig[14, ] <- c(1.44, 1.46, 1.66); p1_orig[15, ] <- c(1.98, 2.06, 2.11)
xo <- rowMeans(p1_orig); Ro <- apply(p1_orig, 1, max) - apply(p1_orig, 1, min)
Xo <- mean(xo); Rbo <- mean(Ro)
cat(sprintf("Original readings: LCL = %.3f  CL = %.3f  UCL = %.3f | outside: %s\n",
            Xo - A2 * Rbo, Xo, Xo + A2 * Rbo,
            paste(id[xo < Xo - A2 * Rbo | xo > Xo + A2 * Rbo], collapse = ", ")))
cat(sprintf("Original readings: Cpk = %.3f | s(X-bar) = %.4f | 2 x SE = %.4f s\n",
            (Xo - LSL) / (3 * Rbo / d2), sd(xo), 2 * sd(xo) / sqrt(2)))

# Figure 4: X-bar and R charts
par(mfrow = c(2, 1), mar = c(4, 4.5, 2, 4))
plot(1:20, xbar, type = "b", pch = 15, col = navy, lwd = 1.5,
     ylim = range(c(xbar, UCLx, LCLx)) + c(-0.03, 0.03), xaxt = "n",
     xlab = "Subgroup (helicopter)", ylab = "X-bar (s)", main = "Phase 1: X-bar chart")
axis(1, at = 1:20); abline(h = Xbb, col = navy, lty = 3)
abline(h = c(UCLx, LCLx), col = red, lty = 2, lwd = 1.5)
mtext(c("UCL", "CL", "LCL"), side = 4, at = c(UCLx, Xbb, LCLx), las = 1, line = 0.5, cex = 0.8)
plot(1:20, R, type = "b", pch = 15, col = navy, lwd = 1.5,
     ylim = c(0, UCLr + 0.05), xaxt = "n",
     xlab = "Subgroup (helicopter)", ylab = "R (s)", main = "Phase 1: R chart")
axis(1, at = 1:20); abline(h = Rbar, col = navy, lty = 3)
abline(h = c(UCLr, LCLr), col = red, lty = 2, lwd = 1.5)
mtext(c("UCL", "CL", "LCL"), side = 4, at = c(UCLr, Rbar, LCLr), las = 1, line = 0.5, cex = 0.8)
par(mfrow = c(1, 1), mar = c(5, 4.5, 3, 1))

# Figure 5: histogram with LSL
hist(as.vector(p1), breaks = seq(1.4, 2.2, 0.05), col = light, border = navy,
     xlab = "Flight time (s)", main = "Phase 1: flight times and LSL")
abline(v = LSL, col = red, lwd = 2.5); abline(v = Xbb, col = navy, lty = 2, lwd = 2)
legend("topright", bty = "n", legend = c("LSL = 1.50 s", "Mean"),
       col = c(red, navy), lty = c(1, 2), lwd = 2)

# ---------------------------------------------------------------------
# Section 5: Phase 2 - 2^3 full factorial DOE
# A: rotor length (6 / 10 cm), B: body length (6 / 10 cm), C: clips (1 / 2)
# ---------------------------------------------------------------------
s_xbar <- 0.1278                          # from Section 4.5
A <- c(-1,  1, -1,  1, -1,  1, -1,  1)
B <- c(-1, -1,  1,  1, -1, -1,  1,  1)
C <- c(-1, -1, -1, -1,  1,  1,  1,  1)
run <- paste0("D-", 1:8)
p2 <- matrix(c(1.33, 1.54, 1.50,   1.92, 1.71, 1.61,   1.56, 1.38, 1.24,
               2.31, 2.17, 1.84,   1.60, 1.53, 1.51,   1.93, 1.96, 2.01,
               1.63, 1.51, 1.64,   1.91, 1.87, 2.12), ncol = 3, byrow = TRUE)
y <- rowMeans(p2)
cat("Randomized flight order: D-5 D-2 D-7 D-1 D-8 D-3 D-6 D-4\n")

cols <- data.frame(A, B, C, AB = A*B, AC = A*C, BC = B*C, ABC = A*B*C)
print(data.frame(Run = run, cols, Drop1 = p2[,1], Drop2 = p2[,2], Drop3 = p2[,3], ybar = round(y, 3)))
effects <- sapply(cols, function(s) mean(y[s == 1]) - mean(y[s == -1]))
SE <- s_xbar / sqrt(2); limit <- 2 * SE
eff_tab <- data.frame(Term = names(effects), Effect = round(effects, 4),
                      Significant = ifelse(abs(effects) > limit, "Yes", "No"))
print(eff_tab[order(-abs(eff_tab$Effect)), ], row.names = FALSE)

grand <- mean(y)
sig <- names(effects)[abs(effects) > limit]
yhat <- grand + sum(abs(effects[sig]) / 2)
cat("\n===== Phase 2 summary =====\n")
cat(sprintf("Grand mean = %.4f s | SE = %.4f s | 2 x SE = %.4f s\n", grand, SE, limit))
cat("Significant terms:", sig, "\n")
cat(sprintf("Best observed run: %s (%.4f s)\n", run[which.max(y)], max(y)))
cat(sprintf("Predicted mean at A+ = %.4f s\n", yhat))
cat(sprintf("t-based limit (df = 19): %.4f s\n", qt(0.975, 19) * SE))

# Figure 6: Pareto of effects
par(mar = c(4.5, 4.5, 3, 1))
o <- order(abs(effects))
barplot(abs(effects)[o], horiz = TRUE, las = 1,
        col = ifelse(abs(effects)[o] > limit, navy, "grey75"), border = NA,
        xlim = c(0, max(abs(effects), limit) * 1.15),
        xlab = "|Effect| (s)", main = "Pareto of effects")
abline(v = limit, col = red, lty = 2, lwd = 2)
legend("bottomright", bty = "n",
       legend = c("Significant", "Not significant", sprintf("2 x SE = %.3f s", limit)),
       fill = c(navy, "grey75", NA), border = NA, lty = c(NA, NA, 2), lwd = c(NA, NA, 2),
       col = c(NA, NA, red))

# Figure 7: main-effect plots
yl <- range(y) + c(-0.05, 0.05)
par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
main_plot <- function(f, name, labs) {
  m <- c(mean(y[f == -1]), mean(y[f == 1]))
  plot(1:2, m, type = "b", pch = 15, lwd = 2, col = navy, ylim = yl, xlim = c(0.7, 2.3),
       xaxt = "n", xlab = name, ylab = "Mean flight time (s)", main = name)
  axis(1, at = 1:2, labels = labs)
  abline(h = mean(y), lty = 3, col = red)
}
main_plot(A, "A: Rotor length", c("6 cm", "10 cm"))
main_plot(B, "B: Body length",  c("6 cm", "10 cm"))
main_plot(C, "C: Paper clips",  c("1", "2"))

# Figure 8: interaction plots
int_plot <- function(f1, f2, n1, n2, l1, l2) {
  lo <- c(mean(y[f1 == -1 & f2 == -1]), mean(y[f1 == 1 & f2 == -1]))
  hi <- c(mean(y[f1 == -1 & f2 ==  1]), mean(y[f1 == 1 & f2 ==  1]))
  plot(1:2, lo, type = "b", pch = 15, lwd = 2, col = navy, lty = 1, ylim = yl, xlim = c(0.7, 2.3),
       xaxt = "n", xlab = n1, ylab = "Mean flight time (s)", main = paste(n1, "x", n2))
  lines(1:2, hi, type = "b", pch = 17, lwd = 2, col = red, lty = 2)
  axis(1, at = 1:2, labels = l1)
  legend("topleft", bty = "n", title = n2, legend = l2,
         col = c(navy, red), pch = c(15, 17), lty = c(1, 2), lwd = 2)
}
int_plot(A, B, "A", "B", c("6 cm", "10 cm"), c("6 cm", "10 cm"))
int_plot(A, C, "A", "C", c("6 cm", "10 cm"), c("1 clip", "2 clips"))
int_plot(B, C, "B", "C", c("6 cm", "10 cm"), c("1 clip", "2 clips"))
par(mfrow = c(1, 1))

# ---------------------------------------------------------------------
# Section 6: Phase 3 - Confirmation and control
# Setting: A+ B+ C- (10 cm rotor, 10 cm body, 1 clip), 12 helicopters x 3 drops
# ---------------------------------------------------------------------
navy <- "navy"; red <- "red3"; light <- "#DCE1EE"
LSL <- 1.50
A2 <- 1.023; D3 <- 0; D4 <- 2.574; d2 <- 1.693
yhat_A <- 1.947; y_D4 <- 2.107             # from Section 5.5

p3 <- matrix(c(
  2.11, 1.97, 2.04,   2.09, 1.99, 1.97,   1.93, 1.91, 2.07,   1.89, 1.88, 1.88,
  2.11, 2.13, 1.94,   2.32, 2.19, 2.21,   1.84, 1.96, 1.88,   2.07, 2.07, 2.09,
  2.14, 2.06, 2.09,   2.39, 2.17, 2.22,   1.99, 2.20, 2.21,   2.09, 2.17, 2.17),
  ncol = 3, byrow = TRUE)
id3 <- sprintf("P3-%02d", 1:12)

# Phase 1 data repeated here so this block runs on its own
p1 <- matrix(c(
  1.79, 1.56, 1.54,   1.54, 1.59, 1.54,   1.54, 1.59, 1.54,   1.53, 1.64, 1.54,
  1.66, 2.09, 1.63,   1.48, 1.70, 1.60,   2.00, 1.91, 1.56,   1.48, 1.87, 2.01,
  2.11, 1.85, 1.93,   1.74, 1.76, 1.98,   2.01, 1.99, 1.86,   1.78, 1.84, 2.02,
  1.53, 1.59, 1.81,   1.68, 1.88, 1.76,   1.83, 1.84, 1.78,   2.06, 1.64, 1.79,
  1.91, 1.73, 1.88,   1.78, 1.81, 1.88,   1.76, 1.61, 1.76,   1.96, 1.77, 1.83),
  ncol = 3, byrow = TRUE)

spc <- function(m) {
  xb <- rowMeans(m); r <- apply(m, 1, max) - apply(m, 1, min)
  X <- mean(xb); Rb <- mean(r); s <- Rb / d2; sd_all <- sd(as.vector(m))
  list(xbar = xb, R = r, Xbb = X, Rbar = Rb,
       LCLx = X - A2 * Rb, UCLx = X + A2 * Rb, LCLr = D3 * Rb, UCLr = D4 * Rb,
       sigma = s, s_xbar = sd(xb), sd_all = sd_all,
       Cpk = (X - LSL) / (3 * s), Ppk = (mean(m) - LSL) / (3 * sd_all),
       below = mean(m < LSL) * 100)
}
run_same_side <- function(x, cl) { s <- sign(x - cl); max(rle(s)$lengths) }
run_trend <- function(x) { r <- rle(sign(diff(x))); max(r$lengths) + 1 }

ph1 <- spc(p1); ph3 <- spc(p3)
out3_x <- which(ph3$xbar > ph3$UCLx | ph3$xbar < ph3$LCLx)
out3_r <- which(ph3$R > ph3$UCLr | ph3$R < ph3$LCLr)

print(data.frame(Heli = id3, Drop1 = p3[,1], Drop2 = p3[,2], Drop3 = p3[,3],
                 Xbar = round(ph3$xbar, 3), R = round(ph3$R, 2),
                 Status = ifelse(1:12 %in% out3_x,
                                 ifelse(ph3$xbar > ph3$UCLx, "Above UCL", "Below LCL"), "")))

cat("\n===== Phase 3 summary =====\n")
cat(sprintf("X-double-bar = %.4f s | R-bar = %.4f s\n", ph3$Xbb, ph3$Rbar))
cat(sprintf("X-bar chart: LCL = %.4f  CL = %.4f  UCL = %.4f\n", ph3$LCLx, ph3$Xbb, ph3$UCLx))
cat(sprintf("R chart:     LCL = %.4f  CL = %.4f  UCL = %.4f\n", ph3$LCLr, ph3$Rbar, ph3$UCLr))
cat("X-bar points outside limits:", ifelse(length(out3_x) == 0, "none", paste(id3[out3_x], collapse = ", ")), "\n")
cat("R points outside limits:    ", ifelse(length(out3_r) == 0, "none", paste(id3[out3_r], collapse = ", ")), "\n")
cat("Longest run on one side (R):", run_same_side(ph3$R, ph3$Rbar), "| longest trend (X-bar):", run_trend(ph3$xbar), "\n")
cat(sprintf("sigma-hat = %.4f s | s(X-bar) = %.4f s | expected s(X-bar) from R-bar = %.4f s\n",
            ph3$sigma, ph3$s_xbar, ph3$sigma / sqrt(3)))
cat(sprintf("Cpk = %.3f | Ppk = %.3f (overall sd = %.4f s) | drops below LSL: %.1f%%\n",
            ph3$Cpk, ph3$Ppk, ph3$sd_all, ph3$below))

# Prediction vs. actual
tt <- t.test(ph3$xbar, mu = yhat_A)
cat(sprintf("\nObserved mean %.3f s | prediction (A only) %.3f s | best DOE run D-4 %.3f s\n",
            ph3$Xbb, yhat_A, y_D4))
cat(sprintf("95%% CI of the Phase 3 mean: %.3f to %.3f s | t = %.2f, p = %.4f\n",
            tt$conf.int[1], tt$conf.int[2], tt$statistic, tt$p.value))

# Before vs. after
ba <- data.frame(
  Measure = c("Mean flight time X-double-bar", "Average range R-bar", "sigma-hat = R-bar/d2",
              "s(X-bar)", "Overall SD of drops", "Cpk (LSL = 1.50 s)", "Ppk (LSL = 1.50 s)",
              "Drops below LSL (%)"),
  Phase1 = round(c(ph1$Xbb, ph1$Rbar, ph1$sigma, ph1$s_xbar, ph1$sd_all, ph1$Cpk, ph1$Ppk, ph1$below), 3),
  Phase3 = round(c(ph3$Xbb, ph3$Rbar, ph3$sigma, ph3$s_xbar, ph3$sd_all, ph3$Cpk, ph3$Ppk, ph3$below), 3))
cat("\n===== Before vs. after =====\n"); print(ba, row.names = FALSE)

# Variance components: one-way ANOVA with helicopter as the factor
timer_diff <- c(1.89, 1.64, 1.82, 1.79, 1.91, 1.76, 1.83, 1.99, 1.79, 1.81) -
              c(1.91, 1.71, 1.76, 1.63, 1.86, 1.91, 1.91, 1.86, 1.91, 1.93)
s_meas <- sd(timer_diff) / sqrt(2)
vc <- function(m, label) {
  dd <- data.frame(t = as.vector(t(m)), h = factor(rep(1:nrow(m), each = 3)))
  a <- anova(lm(t ~ h, data = dd))
  msb <- a[["Mean Sq"]][1]; msw <- a[["Mean Sq"]][2]; sb2 <- max((msb - msw) / 3, 0)
  cat(sprintf("%s: F(%d, %d) = %.2f, p = %.2g | s_within = %.3f s | s_between = %.3f s | between share = %.0f%% | timing share of within = %.0f%%\n",
      label, a$Df[1], a$Df[2], a[["F value"]][1], a[["Pr(>F)"]][1], sqrt(msw), sqrt(sb2),
      100 * sb2 / (sb2 + msw), 100 * s_meas^2 / msw))
}
vc(p1, "Phase 1"); vc(p3, "Phase 3")

# Figure 9: Phase 3 X-bar and R charts
par(mfrow = c(2, 1), mar = c(4, 4.5, 2, 4))
ptcol <- ifelse(1:12 %in% out3_x, red, navy)
plot(1:12, ph3$xbar, type = "b", pch = 15, col = navy, lwd = 1.5,
     ylim = range(c(ph3$xbar, ph3$UCLx, ph3$LCLx)) + c(-0.03, 0.03), xaxt = "n",
     xlab = "Subgroup (helicopter)", ylab = "X-bar (s)", main = "Phase 3: X-bar chart")
points(1:12, ph3$xbar, pch = 15, col = ptcol, cex = 1.3)
axis(1, at = 1:12, labels = id3, cex.axis = 0.75); abline(h = ph3$Xbb, col = navy, lty = 3)
abline(h = c(ph3$UCLx, ph3$LCLx), col = red, lty = 2, lwd = 1.5)
mtext(c("UCL", "CL", "LCL"), side = 4, at = c(ph3$UCLx, ph3$Xbb, ph3$LCLx), las = 1, line = 0.5, cex = 0.8)
plot(1:12, ph3$R, type = "b", pch = 15, col = navy, lwd = 1.5,
     ylim = c(0, ph3$UCLr + 0.05), xaxt = "n",
     xlab = "Subgroup (helicopter)", ylab = "R (s)", main = "Phase 3: R chart")
axis(1, at = 1:12, labels = id3, cex.axis = 0.75); abline(h = ph3$Rbar, col = navy, lty = 3)
abline(h = c(ph3$UCLr, ph3$LCLr), col = red, lty = 2, lwd = 1.5)
mtext(c("UCL", "CL", "LCL"), side = 4, at = c(ph3$UCLr, ph3$Rbar, ph3$LCLr), las = 1, line = 0.5, cex = 0.8)
par(mfrow = c(1, 1), mar = c(5, 4.5, 3, 1))

# Figure 10: staged X-bar chart (each phase with its own limits)
# Two panels of equal width with a shared y-axis, so Phase 3 is not squeezed
yl10 <- c(1.45, 2.32)
stage_panel <- function(s, ids, title, pch, left) {
  n <- length(s$xbar)
  par(mar = c(5.5, if (left) 4.5 else 0.5, 3, 3.2))
  plot(1:n, s$xbar, type = "n", ylim = yl10, xlim = c(0.5, n + 0.5),
       xaxt = "n", yaxt = if (left) "s" else "n",
       xlab = "", ylab = if (left) "X-bar (s)" else "", main = title)
  axis(1, at = 1:n, labels = ids, cex.axis = 0.7, las = 2)
  title(xlab = "Subgroup (helicopter)", line = 4)
  abline(h = c(s$UCLx, s$LCLx), col = red, lty = 2, lwd = 1.5)
  abline(h = s$Xbb, col = navy, lty = 3)
  abline(h = LSL, col = red, lwd = 2)
  lines(1:n, s$xbar, type = "b", pch = pch, col = navy, lwd = 1.5)
  out <- which(s$xbar > s$UCLx | s$xbar < s$LCLx)
  points(out, s$xbar[out], pch = pch, col = red, cex = 1.4)
  mtext(c("UCL", "CL", "LCL", "LSL"), side = 4, at = c(s$UCLx, s$Xbb, s$LCLx, LSL),
        las = 1, line = 0.3, cex = 0.75, col = c("black", "black", "black", red))
}
layout(matrix(1:2, nrow = 1), widths = c(1.1, 1))
par(oma = c(0, 0, 2, 0))
stage_panel(ph1, sprintf("P1-%02d", 1:20), "Phase 1: baseline", 15, TRUE)
stage_panel(ph3, id3, "Phase 3: A+ B+ C-", 17, FALSE)
mtext("Staged X-bar chart", outer = TRUE, font = 2, cex = 1.2)
layout(1); par(oma = c(0, 0, 0, 0), mar = c(5, 4.5, 3, 1))

# Figure 11: flight-time distributions before and after, with the LSL
hist(as.vector(p1), breaks = seq(1.4, 2.45, 0.05), col = light, border = navy,
     ylim = c(0, 14), xlab = "Flight time (s)", main = "Flight times: Phase 1 vs Phase 3")
hist(as.vector(p3), breaks = seq(1.4, 2.45, 0.05), col = adjustcolor(red, 0.45),
     border = red, add = TRUE)
abline(v = LSL, col = red, lwd = 2.5)
legend("topright", bty = "n", legend = c("Phase 1 (60 drops)", "Phase 3 (36 drops)", "LSL = 1.50 s"),
       fill = c(light, adjustcolor(red, 0.45), NA), border = c(navy, red, NA),
       lty = c(NA, NA, 1), lwd = c(NA, NA, 2.5), col = c(NA, NA, red))
