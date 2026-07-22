# Statistical design

## Demonstration I: failure-mechanism shift

The source-normal condition is

\[
X\mid Z=0 \sim \mathcal N_2(0,I_2),
\]

with the locked score \(s_f(x)=x_1^2+x_2^2\) and threshold
\(c=F^{-1}_{\chi^2_2}(0.95)\). The threshold is fixed before any ORP is generated.

Three abnormal reference conditions are evaluated:

- large mean shift: \(\mathcal N_2((3,3)^\top,I_2)\);
- correlation shift: zero mean with correlation 0.95;
- gradual-drift mixture: \(U\sim\mathrm{Uniform}(0,1.5)\), \(X\mid U=u\sim\mathcal N_2((u,u)^\top,I_2)\).

The primary estimand is observation-level sensitivity. The experiment uses 1,000 Monte Carlo replications, 1,000 normal observations, and 200 abnormal observations per reference condition. Individual probabilities use Wilson intervals. Independent sensitivity differences use Newcombe hybrid score intervals.

The illustrative decision constants are:

- TAC threshold: 0.80;
- ETC degradation margin: 0.10.

## Demonstration II: two-phase verification

A phase-1 finite frame contains machine-periods with recorded regime, score, and locked alert. True anomaly status is hidden before phase-2 selection.

For finite-frame sensitivity,

\[
\theta_1 = \frac{\sum_{i\in U_1} A_iY_i}{\sum_{i\in U_1}Y_i},
\]

probability audits use the design-weighted estimator

\[
\widehat\theta_1 =
\frac{\sum_i V_iA_iY_i/\pi_i}{\sum_iV_iY_i/\pi_i}.
\]

Horvitz-Thompson totals are combined as a Hajek ratio. Variance is estimated by stratified finite-population Taylor linearization.

Probability designs:

- simple random verification;
- alert-enriched verification;
- score-stratified verification;
- score-by-regime verification.

An operator-selected review is included only to demonstrate the consequences of unknown inclusion probabilities.

## Engineering allocation

Under resource budget \(B\), the anticipated Neyman allocation uses

\[
n_h \propto \frac{N_hS_h^{(0)}}{\sqrt{c_h}},
\qquad \sum_hc_hn_h\leq B.
\]

Planning rates and verification costs are fixed before sampling. Hidden anomaly labels are never used in allocation.
