# Figures for the Spatial Effort Allocation section of concept-spatial.qmd; same equations as the engine
suppressMessages(library(ggplot2))
Out <- "images"  # run from the openMSETechGuide project root
Col <- c("#2a78d6", "#eb6834", "#1baf7a"); Surface <- "#fcfcfb"; Ink <- "#0b0b0b"; Ink2 <- "#52514e"
Theme <- theme_minimal(base_size = 12) + theme(
  plot.background = element_rect(fill = Surface, colour = NA), panel.background = element_rect(fill = Surface, colour = NA),
  panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = "#e6e5e0", linewidth = 0.3),
  text = element_text(colour = Ink), axis.text = element_text(colour = Ink2), strip.text = element_text(face = "bold", hjust = 0),
  legend.position = "top", legend.justification = "left", legend.title = element_blank(), plot.title.position = "plot")

hfun <- function(F) ifelse(F > 1e-6, -expm1(-F) / F, 1 - F / 2)
efun <- function(F) ifelse(F > 1e-6, 1 - F * exp(-F) / -expm1(-F), F / 2)
# b: valued exploitable biomass per area; A: area size; qE: fishing pressure if spread evenly
Allocate <- function(b, A, qE, lambda) {
  D <- A * (b / A)^lambda; D <- D / sum(D)
  if (lambda == 0) return(list(D = A, F = rep(qE, length(A))))
  for (i in 1:5000) {
    F <- qE * D / A; u <- b / A * hfun(F)
    T <- A * u^lambda; T <- T / sum(T)
    if (max(abs(T - D)) < 1e-12) break
    g <- 1 / (1 + lambda * max(efun(F)))
    D <- exp((1 - g) * log(D) + g * log(T)); D <- D / sum(D)
  }
  list(D = D, F = qE * D / A, CPUE = b / A * hfun(qE * D / A))
}
Save <- function(p, file, w = 7, h = 3.6) ggsave(file.path(Out, file), p, width = w, height = h, dpi = 200, bg = Surface)

# Example: inshore bay = 20% of the fishing grounds, 50% of the fish
A <- c(Inshore = 0.2, Offshore = 0.8); B <- c(0.5, 0.5); qE <- 0.3

## Figure 1: effort share and F by Targeting
d1 <- do.call(rbind, lapply(c(0, 1, 3), \(lam) {
  r <- Allocate(B, A, qE, lam)
  rbind(data.frame(Targeting = lam, Area = names(A), Measure = "Share of fishing effort", Value = r$D),
        data.frame(Targeting = lam, Area = names(A), Measure = "Fishing mortality (F)", Value = r$F))
}))
d1$Targeting <- factor(paste("Targeting =", d1$Targeting), levels = paste("Targeting =", c(0, 1, 3)))
d1$Measure <- factor(d1$Measure, levels = c("Share of fishing effort", "Fishing mortality (F)"))
d1$Area <- factor(d1$Area, levels = names(A))
print(d1)
p1 <- ggplot(d1, aes(Targeting, Value, fill = Area)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7, colour = Surface, linewidth = 0.6) +
  geom_text(aes(label = formatC(Value, format = "f", digits = 2)), position = position_dodge(width = 0.75), vjust = -0.4, size = 3.2, colour = Ink2) +
  facet_wrap(~Measure, scales = "free_y") + scale_fill_manual(values = Col[1:2]) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) + labs(x = NULL, y = NULL) + Theme
Save(p1, "spatial-effort-targeting.png")

## Figure 2: share of effort in the inshore bay as Targeting increases, light vs heavy fishing
d2 <- do.call(rbind, lapply(c(0.05, 1), \(qe) data.frame(
  Targeting = seq(0, 6, by = 0.1), Pressure = if (qe < 0.5) "Light fishing (F about 0.05)" else "Heavy fishing (F about 1)",
  Share = sapply(seq(0, 6, by = 0.1), \(l) Allocate(B, A, qe, l)$D[1]))))
d2$Pressure <- factor(d2$Pressure, levels = c("Light fishing (F about 0.05)", "Heavy fishing (F about 1)"))
p2 <- ggplot(d2, aes(Targeting, Share, colour = Pressure)) +
  geom_hline(yintercept = c(0.2, 0.5), colour = Ink2, linewidth = 0.3, linetype = "dashed") +
  annotate("text", x = 6, y = c(0.2, 0.5), label = c("share of the fishing grounds", "share of the fish"), hjust = 1, vjust = -0.5, size = 3.2, colour = Ink2) +
  geom_line(linewidth = 1) + scale_colour_manual(values = Col[c(1, 2)]) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(x = "Targeting", y = "Effort in the inshore bay") + Theme + theme(panel.grid.major.x = element_line(colour = "#e6e5e0", linewidth = 0.3))
Save(p2, "spatial-effort-depletion.png", h = 3.8)
print(subset(d2, Targeting %in% c(0, 1, 3, 6)))

## Figure 3: catch-and-release zone. Recreational fleet; marine park = 30% of grounds and of fish,
## all fish released there; elsewhere fish over the size limit are kept
Ap <- c(Park = 0.3, Outside = 0.7)
d3 <- do.call(rbind, lapply(c(0, 0.25, 0.5, 1), \(rv) {
  b <- c(0.3 * rv, 0.7 * (0.6 + 0.4 * rv))  # outside: 60% of the selected catch is kept
  r <- Allocate(b, Ap, 0.3, 1)
  data.frame(ReleaseValue = paste("ReleaseValue =", rv), Area = c("Catch-and-release park", "Open area"), Share = r$D)
}))
d3$ReleaseValue <- factor(d3$ReleaseValue, levels = unique(d3$ReleaseValue))
d3$Area <- factor(d3$Area, levels = c("Catch-and-release park", "Open area"))
print(d3)
p3 <- ggplot(d3, aes(ReleaseValue, Share, fill = Area)) +
  geom_col(width = 0.6, colour = Surface, linewidth = 0.6) +
  geom_text(aes(label = ifelse(Share > 0, scales::percent(Share, accuracy = 1), "")), position = position_stack(vjust = 0.5), size = 3.2, colour = "white") +
  scale_fill_manual(values = Col[c(3, 1)]) + scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.02))) +
  labs(x = NULL, y = "Share of fishing effort") + Theme
Save(p3, "spatial-effort-release.png", h = 3.6)

## numbers quoted in the text
cat("closure of inshore bay: all effort offshore, F offshore =", qE / 0.8, "\n")
r1 <- Allocate(B, A, qE, 1); cat("lambda1 CPUE ratio inshore/offshore", r1$CPUE[1] / r1$CPUE[2], "\n")
r3 <- Allocate(B, A, qE, 3); cat("lambda3 CPUE ratio", r3$CPUE[1] / r3$CPUE[2], "\n")
r10 <- Allocate(B, A, 1, 10); cat("lambda10 heavy CPUE ratio", r10$CPUE[1] / r10$CPUE[2], " share", r10$D[1], "\n")
