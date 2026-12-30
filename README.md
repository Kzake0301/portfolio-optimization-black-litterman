# portfolio-optimization-black-litterman
Equity portfolio research in R: Markowitz optimization, Fama–French–Carhart factor attribution &amp; Black–Litterman ETF allocation
# Portfolio Optimization, Factor Attribution & Black–Litterman Allocation

An end-to-end empirical asset management study in **R** spanning two sequential research reports from the MSc in Finance program at **National Taiwan University (NTU)**, co-authored with Pham Chieu Khanh Anh.

The project moves from backward-looking diagnostics (**Markowitz optimization, CAPM/FF3/FF5 factor regressions, international performance attribution, and return decomposition**) to forward-looking **equilibrium-anchored Black–Litterman ETF portfolio construction** with currency hedging.

---

## Part 1 — Portfolio Optimization & Multi-Factor Analysis
**Folder:** `part1_markowitz_ff5/` · **Sample:** 20 U.S. equities, Jan 2015 – Dec 2025 (132 monthly returns; Kenneth French Data Library)

- **Markowitz Efficient Frontier (Long-Only):** Re-weighting from equal-weighted to minimum variance cut monthly volatility by **33%** (**6.18% → 4.13%**) and halved market beta (**1.04 → 0.57**), though concentration rose (20 → 8 stocks; effective N = 4.8) and annualized Sharpe declined (**0.54 → 0.40**).
- **CAPM / FF3 / FF5 Regressions:** Adding Size (SMB) and Value (HML) lifted explanatory power from **R² = 0.733 to 0.839** (*F* = 41.95, *p* < 0.001). Adding Profitability (RMW) and Investment (CMA) added no significant explanatory power (Adj. R² fell from 0.835 to 0.833; *p* = 0.731).

## Part 2 — Attribution, Factor Decomposition & Black–Litterman
**Folder:** `part2_attribution_black_litterman/` · **Samples:** Jan 2024 – Dec 2025 (attribution), Jan 2015 – Dec 2025 (factors), Dec 2021 – Nov 2026 (Black–Litterman)

- **International Performance Attribution:** Against a 60% URTH / 30% VCIT / 10% T-bill benchmark, the active multi-asset portfolio earned **64.93% vs. 30.48%** cumulative return (**Sharpe 2.53 vs. 1.38; IR 2.35**). Decomposed **+24.05 pp** active return into U.S. stock selection (**+10.24 pp**), asset allocation (**+8.89 pp**), and country selection (**+4.92 pp**). Diagnosed a volatility-ratio breach (**1.268 vs. 1.25 cap**) and modeled cash/position-cap fixes (+1.5 pp cash restores ratio to 1.248).
- **Fama–French–Carhart 4-Factor Decomposition:** Separated active stock selection into **29% (+2.99 pp) factor-driven** return (primarily Momentum: **+4.94 pp**) and **71% (+7.25 pp) statistically insignificant** residual alpha (*α* = 0.30%/mo, *p* = 0.113); validated with developed ex-U.S. factors.
- **Black–Litterman ETF Construction & FX Hedging:** Starting from MSCI World equilibrium (URTH, *A* = 3, *τ* = 0.01) with views on Japan equities (**EWJ +1.50% p.a.**) and global minimum-volatility (**ACWV +1.00% p.a. alpha**), optimal long-only weights are **31.2% URTH, 57.6% EWJ, and 11.2% ACWV**. Splitting direct Japan exposure 50/50 between unhedged EWJ and USD-hedged HEWJ (**50% FX hedge**) reduced portfolio volatility (**13.7% → 12.4%**), cut max drawdown (**−25.1% → −19.6%**), and lifted Sharpe from **0.43 to 0.72**.

---

## Visual Highlights
- <img width="1950" height="2100" alt="factor_loadings_heatmap" src="https://github.com/user-attachments/assets/7ea22349-16bf-4194-84c8-5e2a064a2168" />
- <img width="2600" height="1500" alt="efficient_frontier" src="https://github.com/user-attachments/assets/35f917aa-d126-41a0-87f2-b227e17ed505" />

---

## Repository Structure
```text
├── part1_markowitz_ff5/
│   ├── src/        # R scripts for descriptive analysis, Markowitz & FF3/FF5 regressions
│   ├── figures/    # Key plots exported from R
│   └── report/     # Full research report (PDF)
└── part2_attribution_black_litterman/
    ├── src/        # R scripts for attribution, Carhart decomposition & Black–Litterman
    ├── figures/    # Key plots exported from R
    └── report/     # Full research report (PDF)
