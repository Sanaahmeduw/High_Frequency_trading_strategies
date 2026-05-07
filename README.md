# High-Frequency Trading Strategy Performance Evaluation

> **Comprehensive performance analysis of momentum and mean-reverting strategies using high-frequency data (1-minute intervals) with multiple entry techniques and risk-adjusted metrics.**

## 📋 Project Overview

This project implements and evaluates **quantitative trading strategies** on high-frequency data for PG (Procter & Gamble) stock. The analysis compares two strategy types across three entry techniques, evaluating performance using:

- **Traditional metrics:** Sharpe ratio, maximum drawdown
- **Risk-adjusted metrics:** Sterling ratio, Sortino ratio, Calmar ratio, Upside Potential Ratio (UPR)
- **Cost analysis:** Transaction costs impact ($1.5 per trade)
- **Trading frequency:** Daily transaction analysis

### Strategy Types

| Strategy | Logic | Market Exposure |
|----------|-------|----------------|
| **Momentum (Trend Following)** | Price > MA → Long; Price < MA → Short | Always in market |
| **Mean-Reverting (Contrarian)** | Price > MA → Short; Price < MA → Long | Always in market |

### Entry Techniques

| Technique | Description | Parameters |
|-----------|-------------|------------|
| **Single Moving Average (1MA)** | Price crosses SMA(10) | 10-minute SMA |
| **Double Moving Average (2MA)** | Fast SMA(5) crosses Slow SMA(50) | 5-min & 50-min SMA |
| **Volatility Breakout (VB)** | Price breaks SMA(50) ± 2×σ(30) | 50-min SMA, 30-min rolling SD, multiplier=2.0 |

### Trading Constraints

| Constraint | Rule |
|------------|------|
| **Entry blackout** | No positions entered before 9:40 AM |
| **Exit requirement** | All positions closed by 15:50 PM |
| **Transaction cost** | $1.50 per trade |
| **Data frequency** | 1-minute intervals |
| **Trading day** | 6.5 hours (9:30 AM - 4:00 PM) |
| **Effective trading minutes** | 370 minutes/day (excluding 10 min open/close) |

---

## 📊 Methodology
# Mean-Reverting: Price(t-1) > SMA(t-1) → Short; else Long
position.mr <- ifelse(lag(price) > lag(SMA10), -1, 1)
