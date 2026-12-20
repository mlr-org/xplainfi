# Simulation DGPs for Feature Importance Method Comparison

These data generating processes (DGPs) are designed to illustrate
specific strengths and weaknesses of different feature importance
methods like PFI, CFI, and RFI. Each DGP focuses on one primary
challenge to make the differences between methods clear.

The `_nonlinear` variants change only the link functions of a base DGP
and keep everything else (features, roles, noise) identical, so each
base/variant pair differs in exactly one respect. They exist where
nonlinearity is methodologically interesting on its own, not for
completeness: the interaction case is already covered by
[mlr3::mlr_task_generators_friedman1](https://mlr3.mlr-org.com/reference/mlr_task_generators_friedman1.html),
and the confounded and mediated scenarios gain nothing from a nonlinear
link.

## Usage

``` r
sim_dgp_correlated(n = 500L, r = 0.9)

sim_dgp_correlated_nonlinear(n = 500L, r = 0.9)

sim_dgp_toeplitz(n = 500L, p = 4L, r = 0.5, beta = seq(0, 1, length.out = p))

sim_dgp_toeplitz_nonlinear(
  n = 500L,
  p = 4L,
  r = 0.5,
  beta = seq(0, 1, length.out = p)
)

sim_dgp_mediated(n = 500L)

sim_dgp_confounded(n = 500L, hidden = TRUE)

sim_dgp_interactions(n = 500L)

sim_dgp_independent(n = 500L)

sim_dgp_independent_nonlinear(n = 500L)
```

## Arguments

- n:

  (`integer(1)`: `500L`) Number of observations to generate.

- r:

  (`numeric(1)`: `0.9`) Correlation between x1 and x2. Must be between
  -1 and 1.

- p:

  (`integer(1)`: `4L`) Number of features.

- beta:

  (`numeric(p)`: `seq(0, 1, length.out = p)`) Linear coefficients of the
  features.

- hidden:

  (`logical(1)`: `TRUE`) Whether to hide the confounder from the
  returned task. If `FALSE`, the confounder is included as a feature,
  allowing direct adjustment. If `TRUE` (default), only the proxy is
  available, simulating unmeasured confounding.

## Value

A regression task
([mlr3::TaskRegr](https://mlr3.mlr-org.com/reference/TaskRegr.html))
with [data.table](https://rdrr.io/pkg/data.table/man/data.table.html)
backend.

## Details

**Correlated Features DGP:** This DGP creates highly correlated
predictors where PFI will show artificially low importance due to
redundancy, while CFI will correctly identify each feature's conditional
contribution.

**Mathematical Model:** \$\$(X_1, X_2)^T \sim \text{MVN}(0, \Sigma)\$\$
where \\\Sigma\\ is a \\2 \times 2\\ covariance matrix with 1 on the
diagonal and correlation \\r\\ on the off-diagonal. \$\$X_3 \sim N(0,1),
\quad X_4 \sim N(0,1)\$\$ \$\$Y = 2 \cdot X_1 + X_3 + \varepsilon\$\$
where \\\varepsilon \sim N(0, 0.2^2)\\.

**Feature Properties:**

- `x1`: Standard normal from MVN, direct causal effect on y (\\\beta =
  2.0\\)

- `x2`: Correlated with `x1` (correlation = `r`), NO causal effect on y
  (\\\beta = 0\\)

- `x3`: Independent standard normal, direct causal effect on y (\\\beta
  = 1.0\\)

- `x4`: Independent standard normal, no effect on y (\\\beta = 0\\)

**Expected Behavior:**

- Will depend on the used learner and the strength of correlation (`r`)

- **Marginal methods** (PFI, Marginal SAGE): Should falsely assign
  importance to x2 due to correlation with x1

- **CFI** Should correctly assign near-zero importance to x2

- x2 is a "spurious predictor" - correlated with causal feature but not
  causal itself

**Correlated Nonlinear DGP:** Identical to the correlated DGP except
that the causal effect of `x1` is a sine. The spurious feature `x2` now
proxies a *non-monotone* effect, and a linear learner recovers little of
the signal from either.

**Mathematical Model:** \$\$(X_1, X_2)^T \sim \text{MVN}(0, \Sigma),
\quad X_3 \sim N(0,1), \quad X_4 \sim N(0,1)\$\$ \$\$Y = 2 \cdot \sin(2
X_1) + X_3 + \varepsilon\$\$ where \\\Sigma\\ has correlation \\r\\ off
the diagonal and \\\varepsilon \sim N(0, 0.2^2)\\.

**Feature Properties:**

- `x1`: Non-monotone causal effect, correlated with `x2`

- `x2`: Correlated with `x1` (correlation = `r`), NO causal effect on y

- `x3`: Independent, linear causal effect (\\\beta = 1.0\\), kept as a
  within-DGP reference

- `x4`: Independent, no effect on y

**Expected Behavior:**

- As for the correlated DGP, but the size of the spurious `x2`
  importance now depends on how well the learner captures the sine, so
  it separates learner flexibility from the marginal-vs-conditional
  question

- A linear learner assigns low importance to `x1` and `x2` alike

**Toeplitz DGP:** A flexible generalization of the correlated DGP to `p`
features with an AR(1) correlation structure, following the
proof-of-concept simulation of the cARFi paper. Correlation decays with
distance in the feature index, so how far spurious importance "leaks"
from a causal feature to its neighbors becomes a function of `r`.

**Mathematical Model:** \$\$X \sim \text{MVN}(0, \Sigma), \quad
\Sigma\_{ij} = r^{\|i - j\|}\$\$ \$\$Y = X \beta + \varepsilon\$\$ where
\\\varepsilon \sim N(0, 1)\\.

**Feature Properties:**

- `x1`, ..., `xp`: Standard normal marginals, \\\text{cor}(X_i, X_j) =
  r^{\|i-j\|}\\

- With the default `beta = seq(0, 1, length.out = p)`, `x1` is a null
  feature correlated `r` with the weakest causal feature `x2`, and
  effects grow with the feature index

**Expected Behavior:**

- **Marginal methods** (PFI, marginal SAGE): Assign importance to `x1`
  through its correlation with `x2`

- **CFI**: Should assign near-zero importance to `x1`

- Importance ranking follows `beta` for both, but the gap between
  neighbors shrinks with `r`

**Toeplitz Nonlinear DGP:** Identical to the toeplitz DGP except that
each feature enters through a symmetric step function (the nonlinear
variant of the cARFi proof-of-concept simulation). The step has zero
linear correlation with the feature, so a linear learner sees no signal
from any feature.

**Mathematical Model:** \$\$Y = g(X) \beta + \varepsilon, \quad g(x) =
\begin{cases} 1 & \|x\| \< \Phi^{-1}(0.75) \\ -1 & \text{otherwise}
\end{cases}\$\$ applied elementwise, with \\X\\ and \\\varepsilon\\ as
in the toeplitz DGP.

**Expected Behavior:**

- As for the toeplitz DGP for flexible learners

- A linear learner assigns near-zero importance to every feature, so
  this separates learner flexibility from the marginal-vs-conditional
  question

**Mediated Effects DGP:** This DGP demonstrates the difference between
total and direct causal effects. Some features affect the outcome only
through mediators.

**Mathematical Model:** \$\$\text{exposure} \sim N(0,1), \quad
\text{direct} \sim N(0,1)\$\$ \$\$\text{mediator} = 0.8 \cdot
\text{exposure} + 0.6 \cdot \text{direct} + \varepsilon_m\$\$ \$\$Y =
1.5 \cdot \text{mediator} + 0.5 \cdot \text{direct} + \varepsilon\$\$
where \\\varepsilon_m \sim N(0, 0.3^2)\\ and \\\varepsilon \sim N(0,
0.2^2)\\.

**Feature Properties:**

- `exposure`: Has no direct effect on y, only through mediator (total
  effect = 1.2)

- `mediator`: Mediates the effect of exposure on y

- `direct`: Has both direct effect on y and effect on mediator

- `noise`: No causal relationship to y

**Causal Structure:** exposure -\> mediator -\> y \<- direct -\>
mediator

**Confounding DGP:** This DGP includes a confounder that affects both a
feature and the outcome. Uses simple coefficients for easy
interpretation.

**Mathematical Model:** \$\$H \sim N(0,1)\$\$ \$\$X_1 = H +
\varepsilon_1\$\$ \$\$\text{proxy} = H + \varepsilon_p, \quad
\text{independent} \sim N(0,1)\$\$ \$\$Y = H + X_1 +
\text{independent} + \varepsilon\$\$ where all \\\varepsilon \sim N(0,
0.5^2)\\ independently.

**Model Structure:**

- Confounder H ~ N(0,1) (potentially unobserved)

- x1 = H + noise (affected by confounder)

- proxy = H + noise (noisy measurement of confounder)

- independent ~ N(0,1) (truly independent)

- y = H + x1 + independent + noise

**Expected Behavior:**

- **PFI**: Will show inflated importance for x1 due to confounding

- **CFI**: Should partially account for confounding through conditional
  sampling and reduce its importance

- **RFI conditioning on proxy**: Should reduce confounding bias by
  conditioning on proxy

**Interaction Effects DGP:** This DGP demonstrates a pure interaction
effect where features have no main effects.

**Mathematical Model:** \$\$Y = 2 \cdot X_1 \cdot X_2 + X_3 +
\varepsilon\$\$ where \\X_j \sim N(0,1)\\ independently and
\\\varepsilon \sim N(0, 0.5^2)\\.

**Feature Properties:**

- `x1`, `x2`: Independent features with ONLY interaction effect (no main
  effects)

- `x3`: Independent feature with main effect only

- `noise1`, `noise2`: No causal effects

**Expected Behavior:**

- Will depend on the used learner and its ability to model interactions

**Independent Features DGP:** This is a baseline scenario where all
features are independent and their effects are additive. All importance
methods should give similar results.

**Mathematical Model:** \$\$Y = 2.0 \cdot X_1 + 1.0 \cdot X_2 + 0.5
\cdot X_3 + \varepsilon\$\$ where \\X_j \sim N(0,1)\\ independently and
\\\varepsilon \sim N(0, 0.2^2)\\.

**Feature Properties:**

- `important1-3`: Independent features with different effect sizes

- `unimportant1-2`: Independent noise features with no effect

**Expected Behavior:**

- **All methods**: Should rank features consistently by their true
  effect sizes

- **Ground truth**: important1 \> important2 \> important3 \>
  unimportant1,2 (approximately 0)

**Independent Nonlinear DGP:** Identical to the independent DGP except
that two of the three causal effects are nonlinear. The effects stay
additive, so this isolates nonlinearity from interactions (for which see
[mlr3::mlr_task_generators_friedman1](https://mlr3.mlr-org.com/reference/mlr_task_generators_friedman1.html)).

**Mathematical Model:** \$\$Y = 2 \cdot \sin(2 X_1) + X_2^2 + 0.5 \cdot
X_3 + \varepsilon\$\$ where \\X_j \sim N(0,1)\\ independently and
\\\varepsilon \sim N(0, 0.2^2)\\.

**Feature Properties:**

- `important1`: Non-monotone (sine) effect

- `important2`: Symmetric (quadratic) effect, so its linear correlation
  with y is zero

- `important3`: Linear effect (\\\beta = 0.5\\), kept as a within-DGP
  reference

- `unimportant1-2`: Independent noise features with no effect

**Expected Behavior:**

- **Flexible learners** (e.g. random forests): Rank important1 and
  important2 above important3

- **Linear learners**: Assign important2 essentially zero importance,
  since a symmetric effect has no linear signal; the importance ranking
  then depends on the learner rather than on the DGP

## Functions

- `sim_dgp_correlated()`: Correlated features demonstrating PFI's
  limitations

- `sim_dgp_correlated_nonlinear()`: Correlated features with a
  non-monotone causal effect

- `sim_dgp_toeplitz()`: Toeplitz-correlated features with graded linear
  effects

- `sim_dgp_toeplitz_nonlinear()`: Toeplitz-correlated features with
  symmetric step effects

- `sim_dgp_mediated()`: Mediated effects showing direct vs total
  importance

- `sim_dgp_confounded()`: Confounding scenario for conditional sampling

- `sim_dgp_interactions()`: Interaction effects between features

- `sim_dgp_independent()`: Independent features baseline scenario

- `sim_dgp_independent_nonlinear()`: Independent features with nonlinear
  additive effects

## References

Ewald F, Bothmann L, Wright M, Bischl B, Casalicchio G, König G (2024).
“A Guide to Feature Importance Methods for Scientific Inference.” In
Longo L, Lapuschkin S, Seifert C (eds.), *Explainable Artificial
Intelligence*, 440–464. ISBN 978-3-031-63797-1.
[doi:10.1007/978-3-031-63797-1_22](https://doi.org/10.1007/978-3-031-63797-1_22)
.

## See also

Other simulation:
[`sim_dgp_ewald()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_ewald.md)

## Examples

``` r
task = sim_dgp_correlated(200)
task$data()
#>               y         x1          x2          x3          x4
#>           <num>      <num>       <num>       <num>       <num>
#>   1:  5.6913952  1.6002013  1.89291568  2.66545484 -0.02333511
#>   2:  0.1996787 -0.6926558  0.09704035  1.54613050  0.31209504
#>   3: -0.4567877  0.4004114  0.71796737 -1.41863575  1.34614109
#>   4: -2.2102972 -0.9572525 -1.10901289 -0.36485489  0.92299278
#>   5: -1.2457665 -0.4042555 -0.78897656 -0.56921802 -0.67560874
#>  ---                                                          
#> 196:  0.8200460  0.3591492  0.99907992  0.09518121  0.60809974
#> 197:  1.2115609  0.8702553  1.15773747 -0.52406307 -0.24949457
#> 198: -0.6387093 -0.9744754 -1.01215124  1.34709516 -0.12234745
#> 199:  0.2711296 -0.1031948 -0.10328596  0.69676150 -0.54746953
#> 200: -2.1420072 -1.0054428  0.34128383 -0.30797217  2.11128415

# With different correlation
task_high_cor = sim_dgp_correlated(200, r = 0.95)
cor(task_high_cor$data()$x1, task_high_cor$data()$x2)
#> [1] 0.9471898
task = sim_dgp_correlated_nonlinear(200)
task$data()
#>               y          x1          x2         x3         x4
#>           <num>       <num>       <num>      <num>      <num>
#>   1: -2.0032159 -0.39353737 -0.07131629 -0.4018413  0.1821219
#>   2: -1.4361666 -1.09736068 -1.02347597  0.2586178 -0.9434065
#>   3:  0.5162739  0.35912679  0.49628477 -0.7730663  0.2931087
#>   4: -0.3255827 -0.10907683  0.49553908  0.3148428  0.3396516
#>   5: -1.7595161 -0.18151354 -0.08288829 -0.9823020  0.1003956
#>  ---                                                         
#> 196:  1.6020701  0.66008700  0.24087658 -0.3103734 -0.5183418
#> 197:  0.5201218  0.67704623  0.81431900 -1.3167523  0.4006107
#> 198: -2.3140679 -0.70498021 -0.91977987 -0.5987215  1.2408485
#> 199: -2.6275831 -0.70592167 -1.05888790 -0.6757011 -1.0922032
#> 200: -0.1796445  0.09663388  0.32611869 -0.6202566  0.8906137
task = sim_dgp_toeplitz(200)
cor(task$data(cols = task$feature_names))
#>           x1        x2        x3        x4
#> x1 1.0000000 0.4073335 0.1951516 0.0520871
#> x2 0.4073335 1.0000000 0.5751674 0.2672805
#> x3 0.1951516 0.5751674 1.0000000 0.4925205
#> x4 0.0520871 0.2672805 0.4925205 1.0000000

# More features, stronger correlation, custom effects
sim_dgp_toeplitz(200, p = 6, r = 0.8, beta = c(1, 0, 1, 0, 1, 0))
#> 
#> ── <TaskRegr> (200x7) ──────────────────────────────────────────────────────────
#> • Target: y
#> • Properties: -
#> • Features (6):
#>   • dbl (6): x1, x2, x3, x4, x5, x6
task = sim_dgp_toeplitz_nonlinear(200)
task$data()
#>               y           x1          x2         x3          x4
#>           <num>        <num>       <num>      <num>       <num>
#>   1: -1.4185784 -0.001361075 -0.79642641 -1.0419726  0.75658460
#>   2:  0.6416782 -0.185015761 -0.01474392 -0.7393912  0.49693577
#>   3:  0.5283223  0.848809256  1.21788144 -0.6455474 -0.64215123
#>   4:  0.8351131  0.649798313  0.18004878  1.5683866 -0.08700136
#>   5: -0.3986203  0.466236986 -0.88996316 -0.5458743  0.46217750
#>  ---                                                           
#> 196: -0.2401271 -0.662288624  0.03150457 -0.6272450 -2.31572869
#> 197:  0.1438238  0.764548651  0.15620492  1.4005620  0.52899820
#> 198: -0.7889724  1.036090641  1.23793473  0.3610611 -0.45517367
#> 199:  1.1632237  1.062736553 -0.49725801 -1.7731038 -1.26133409
#> 200:  0.7912481 -0.704326846 -0.64566028 -1.1082683 -0.19861282
task = sim_dgp_mediated(200)
task$data()
#>               y      direct   exposure   mediator       noise
#>           <num>       <num>      <num>      <num>       <num>
#>   1: -1.6853652 -1.57606177  0.6630636 -0.7698745 -0.49679184
#>   2: -1.5903217 -0.81358627  0.1475558 -0.6893732 -1.12848527
#>   3:  2.4972070  1.18596250  0.4079394  1.2267288 -0.42654012
#>   4:  0.3568445 -0.28159558  1.3476612  0.5557930 -0.54244117
#>   5:  1.5549960 -0.42344868  1.4329651  1.0833971  0.28280538
#>  ---                                                         
#> 196:  2.6606546  0.99918262  0.9818888  1.6346508 -0.09178131
#> 197: -2.1513296 -0.21417639 -1.3544797 -1.3026443 -0.17251053
#> 198:  1.0244755  0.08252118  0.3101906  0.5080757  0.36623319
#> 199: -2.4130738 -0.95729486 -0.9610543 -1.1945839 -1.62782300
#> 200: -1.2308317  0.52827678 -1.5822738 -0.8645350 -0.35736826
# Hidden confounder scenario (traditional)
task_hidden = sim_dgp_confounded(200, hidden = TRUE)
task_hidden$feature_names  # proxy available but not confounder
#> [1] "independent" "proxy"       "x1"         

# Observable confounder scenario
task_observed = sim_dgp_confounded(200, hidden = FALSE)
task_observed$feature_names  # both confounder and proxy available
#> [1] "confounder"  "independent" "proxy"       "x1"         
task = sim_dgp_interactions(200)
task$data()
#>               y     noise1      noise2          x1         x2         x3
#>           <num>      <num>       <num>       <num>      <num>      <num>
#>   1:  1.0772287  1.7971210  0.78511009  0.97527954  0.1700846  1.1307776
#>   2:  0.9087732  0.4461837  0.63768815 -0.79372251  1.0109930  2.3626410
#>   3: -1.4019268 -1.9469956 -0.01584692 -0.87240500  0.7659878 -0.1759930
#>   4: -1.6833265  0.8398921 -1.32148280 -0.99701929  0.6143171  0.1678663
#>   5: -1.1237109 -1.3472921  0.27200073  1.16180694 -0.5943797 -0.1334225
#>  ---                                                                    
#> 196: -1.2940967  2.6029346 -1.25797587 -1.29436927  0.4598699 -0.2629944
#> 197: -3.5025055 -1.5031470 -0.31472858  0.77706824 -1.1589587 -1.0963470
#> 198:  2.4071453 -0.5239626 -0.93286626 -0.04688787  1.0108186  2.3419655
#> 199: -7.7234056  0.2127658 -0.33128543  2.37021802 -1.5304200  0.1700677
#> 200: -1.1036900  0.5583318 -1.08754128  1.34946459 -0.8555075  1.5012336
task = sim_dgp_independent(200)
task$data()
#>                y   important1  important2  important3 unimportant1 unimportant2
#>            <num>        <num>       <num>       <num>        <num>        <num>
#>   1: -2.57226655 -1.237908432 -0.05568004  0.05148993   -1.7828558    0.1336435
#>   2: -0.12306022  0.009997754  0.17375456 -0.66191218   -1.2457973   -0.7531552
#>   3: -4.77727233 -2.339904717  0.69573010 -1.61489054    1.0939692   -0.1805822
#>   4:  0.06293188 -0.174349525 -0.36789544  1.10399218   -0.4983135   -1.1087987
#>   5:  3.92514104  2.192978836 -1.31756317  1.80529954   -0.2587765   -1.0240576
#>  ---                                                                           
#> 196: -1.99197456 -0.665454375 -0.71256166 -0.02290020   -0.6854028    0.6615449
#> 197: -3.35953339 -1.245874376 -0.91596168 -0.23178035   -0.6631278    0.4299471
#> 198: -3.20522087 -0.497190627 -1.58092116 -1.25368681   -0.5999021    1.9581913
#> 199: -0.68899428 -0.356938529 -0.09488697  0.32945525    1.7098699    0.1403978
#> 200:  0.23570626 -0.100196244  0.93196602 -0.94177151   -1.3380226    0.3874486
task = sim_dgp_independent_nonlinear(200)
task$data()
#>               y   important1  important2  important3 unimportant1 unimportant2
#>           <num>        <num>       <num>       <num>        <num>        <num>
#>   1:  3.5689941  0.676130665  1.16112772  0.55808742  -0.72397870   1.36880253
#>   2:  0.3849774  0.001880215 -0.47300332  0.02931555   0.76180715  -0.06981560
#>   3:  0.5685861  0.026364797 -0.17648356  0.32136557   0.68360643  -0.57827916
#>   4: -1.4641942 -0.498291088  0.18476149  0.78197787  -0.65705558   0.96943867
#>   5:  0.3782926  0.602568738 -0.04919854 -2.72644299   0.88069460   0.08380047
#>  ---                                                                          
#> 196:  3.1404824  0.676773596  0.69830862  1.01966826   0.46303001   1.09446296
#> 197:  1.5898023  0.217118312 -0.02057509  1.89491709  -0.13501099   0.91247087
#> 198: -1.4265814 -0.373184275 -0.45442335 -0.67101947   1.45964885  -0.16548217
#> 199:  1.7273577 -1.916169762 -0.41498287  0.67377374  -0.32559928  -0.18978942
#> 200:  3.3309853 -1.119010713 -2.34332435 -1.62458255  -0.09625836  -0.16866286
```
