# ORP specification

An objective reference point is defined by more than the verified rows. In this repository it includes:

1. the target frame or anomaly-generating condition;
2. the locked detector and threshold;
3. the evaluation unit;
4. the reference anomaly-state procedure;
5. the sampling or generation design;
6. the estimator and variance procedure;
7. the inferential objective and decision constants.

## Mechanism-specific ORPs

Each abnormal distribution is an ORP for its own mechanism-specific sensitivity. The internal mean-shift ORP is not treated as a representative sample of every industrial failure.

## Two-phase ORP

The two-phase ORP is

\[
\mathcal O^{(2)}=(U_1,Z_{U_1},d_2,\mathcal V,\widehat\theta,\widehat V),
\]

where \(U_1\) is the phase-1 frame, \(d_2\) is the phase-2 probability design, and \(\mathcal V\) is the verification protocol.

Known inclusion probabilities address phase-2 selection. They do not establish that the phase-1 frame represents a future site, period, machine fleet, or absent failure mechanism.
