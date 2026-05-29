#################SectionS2(Publication Bias Assessment)##############
#see the main file for the export of required libraries

#egger's test for funnel plot asymmetry 
metabias(m.gen, method.bias = "linreg", k.min = 4)

#Duval & Tweedie Trim and Fill Method
#see an example in https://www.tandfonline.com/doi/abs/10.1080/10584609.2020.1843572
# Using all studies
tf <- trimfill(m.gen)
summary(tf)

## Contour-enhanced funnel plot (full data), see https://journals.sagepub.com/doi/full/10.1177/0956797617714579#_i3
par(mar = c(3, 3, 3, 3))
contour <- c(0.9, 0.95, 0.99)

# Define fill colors for contour
col.contour <- c("gray75", "gray85", "gray95")
ld <- c("p < 0.1", "p < 0.05", "p < 0.01")

meta::funnel(tf,
            xlim = c(-3, 4),
            contour = contour,
            col.contour = col.contour)

#3‑parameter selection model (3PSM)

# Fit a random-effects model first
res <- rma.uni(yi = metaGG$g,
               sei = metaGG$se,
               data = metaGG,
               method = "EB")

summary(res)

# Fit a 3-parameter selection model (step-function with 3 regions)
sel <- selmodel(res,
                type  = "stepfun",
                steps=c(.025, 1),   # lowest value > 0
                alternative = "two.sided",    # two-sided p-values
                control = list(maxit = 1000,  # allow more iterations
                               reltol = 1e-8)) # tighter convergence tolerance

summary(sel)

# Extract adjusted effect size
coef(sel)
confint(sel)