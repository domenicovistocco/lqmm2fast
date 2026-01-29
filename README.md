# lqmm2fast

Fast implementation of multilevel quantile mixed models using C++ and Rcpp/Eigen.

## Key Innovation: Two-Level Hierarchical Models

Unlike existing packages (e.g., **lqmm**), **lqmm2fast** handles **two-level** hierarchical structures:

- **Level 1**: Repeated measurements within subjects
- **Level 2**: Subjects nested within groups/centers

**Example**: Patients in hospitals, students in schools, employees in companies

This extends quantile regression to more complex real-world data structures.

**Key Features:**
- ⚡ **10-100x faster** than pure R implementations
- 📊 **Quantile regression** at any quantile level
- 🔄 **Bootstrap inference** for confidence intervals
- 📈 **Multiple quantiles** comparison
- 🎯 **Simple interface** similar to nlme::lme()

## Installation
```r
# From local source
devtools::install_local("path/to/lqmm2fast")

# Or if in package directory
devtools::install()
```

## Quick Start
```r
library(lqmm2fast)
library(nlme)

# Load data
data(Orthodont)

# Fit model at median
fit <- lqmm2_fast(
  fixed = distance ~ age,
  random = ~ 1,
  group = Subject,
  tau = 0.5,
  data = Orthodont
)

print(fit)
```

## Bootstrap Inference
```r
# Calculate confidence intervals
boot_res <- bootstrap_lqmm2(
  fit,
  nboot = 500,
  method = "residual",
  parallel = TRUE
)

print(boot_res)
plot(boot_res)
```

## Multiple Quantiles
```r
# Compare across quantiles
quantiles <- c(0.10, 0.25, 0.50, 0.75, 0.90)

fits <- lapply(quantiles, function(tau) {
  lqmm2_fast(distance ~ age, random = ~ 1, 
             group = Subject, tau = tau, data = Orthodont)
})

# Extract coefficients
coef_matrix <- sapply(fits, coef)
print(coef_matrix)
```

## Complete Examples

See the `examples/` directory for:
- `complete_analysis.R` - Full analysis workflow
- `benchmark.R` - Performance comparison

## Performance

Typical speedup: **10-100x** compared to pure R implementations, depending on:
- Dataset size
- Number of groups
- Model complexity

## Functions

- `lqmm2_fast()` - Fit quantile mixed models
- `bootstrap_lqmm2()` - Bootstrap inference
- `coef()`, `fixed_effects()`, `random_effects()` - Extract estimates
- `print()`, `summary()`, `plot()` - Display results

## Citation

If you use this package, please cite:
```bibtex
@Manual{lqmm2fast,
  title = {lqmm2fast: Fast Multilevel Quantile Mixed Models},
  author = {Marco Geraci, Domenico Vistocco},
  year = {2026},
  note = {R package version 0.1.0},
}
```

## License

GPL (>= 2)

## Author

Domenico Vistocco  
University of Naples
Contact: your.email@domain.com
