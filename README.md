# Modeling Customer Heterogeneity

This week extends last week’s Multinomial Logit (MNL) demand model to include **customer-level heterogeneity** — allowing different people to have different preferences and price sensitivities.

---

## 🎯 Goal
Move from a “one-size-fits-all” demand model to a **personalized** one by introducing interactions and segment-specific parameters.

---

## 🧠 Approach
- Added **continuous heterogeneity** through interactions like `price × total_minutes`, capturing that heavy phone users care less about price.  
- Added **discrete heterogeneity** using segment-based interactions (e.g., `apple:segment`, `price:segment`), estimating separate coefficients for each customer segment.  
- Combined both into a “hybrid” model (`out9`) with individual- and segment-level differences.  
- Compared model fit across 10 specifications using:
  - **Hit Rate** (brand & product level)
  - **McFadden’s Pseudo-R²**
  - **10-fold Cross-Validation (MSPE)**  

---

## ⚙️ Tools & Packages
- **R:** tidyverse, mlogit  
- **Functions:** custom `myplot()` for probability histograms, `cv_mspe()` for cross-validation  

---

## 📊 Key Results
| Model | Description | Hit Rate ↑ | Pseudo-R² ↑ | Cross-Validated MSPE ↓ |
|:------|:-------------|:------------|:-------------|:----------------------|
| out1–out4 | Baseline homogeneous models | Low | Very Low | High |
| out5–out8 | Added continuous & segment heterogeneity | Moderate | Improved | Lower |
| **out9** | **Combined heterogeneity model** | **Best overall** | **Highest** | **Lowest** |

✅ The **out9 model** achieved the best balance of predictive accuracy and interpretability.  
It shows clear segment-level differences in **price sensitivity** and **brand preference**, confirming that not all customers behave alike.

---

## 📈 Visual Output
The figure below shows individual-level choice-probability distributions — illustrating real customer heterogeneity in predicted market shares.

![Choice Probability Distributions](heterogeneity_hist.png)

---

## 🧾 How I’d Explain It
> “I extended my multinomial logit demand model to capture how different customers respond differently to price and brand. I built interaction and segment-based MNLs in R, validated them with 10-fold cross-validation, and visualized customer heterogeneity with probability distributions. The final model predicted demand more accurately and revealed meaningful differences in price sensitivity across segments.”

---

## 🔑 Key Commands
```r
# Interactions
mlogit(choice ~ apple:segment + samsung:segment + price:segment | 0, data=mdat1)

---

*Author: Steven H. King — UC San Diego, 2025*

# Continuous heterogeneity
mlogit(choice ~ phone_id + price + price:total_minutes | 0, data=mdat1)

# Cross-validation
cv_mspe(out9, mdat1)
