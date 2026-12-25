## Unit Root Test with Augmented Dickey-Fuller (ADF) and Phillips-Perron (PP) Estimations  

> **Disclaimer:**
> All estimation results and coding within this repository are not intended to be used as formal reference for research. 
This repository is created only for demonstration purpose of Linear regression estimation with Time series data, using R programming language. 
I recommend readers referring to bibliography for further details regarding the models used as an example.

### Overview
Detecting Unit Root Properties (URP) within Time Series data becomes one of essential aspects that should be performed within Time Series Analysis, particularly in the fields of Economics & Finance. This routine attempts to determine whether economic & financial variables possess such stationary or non-stationary feature. The concept of Stationarity suggests that time-series data mean, variance, and co-variance move constantly over time and do not deviate further, whereas non-stationarity implies on the contrary, thus implying potential long-term effect. So, what does the importance of URP? According to Sharma, Tobing, and Azwar (2018), URP supports policymakers in interpreting intuition behind the data before formulating optimal policy recommendation to influence economic and financial landscapes, as well as modelling econometric estimations based on certain economic theory, like Purchasing Power Parity (PPP) hypothesis for instance.  

Furthermore, there are several benefits which can be generated from testing URP, namely (i) underpins the construction of predictive model of an economic variable and reviews the predictability performance (Devpura, Narayan, & Sharma, 2019; Sharma, 2019); (ii) determines the presence of long-run relationships among variables (Sharma & Syarifuddin, 2019); and (iii) offers rigor confirmation for modelling theoretical-based econometric estimation, such as Structural Vector Autoregression (SVAR) method (Prabheesh & Rahman, 2019; Prabheesh, Anglingkusumo, & Juhro, 2021; Jena _et al._, 2023). Therefore, it is essential to take URP assessment into consideration before estimating econometric models. This repository takes an endeavor to test the stationarity of economic and financial time-series dataset within Indonesian perspective. There are two well-known estimations that will be used, namely Augmented Dickey and Filler (ADF, 1979, 1984) and Phillips and Perron (PP, 1988) Unit Root Tests. 

### Model Representation
**A) Augmented Dickey-Fuller (ADF) Unit Root Test**
ADF approach was coined by David A. Dickey and Wayne A. Fuller back in 1979 and it continues to be implemented by applied researchers in the fields of Economic and Finance until present day. In 1984, Said and Dickey (1984) argued that methods for detecting unit roots in autoregressive and autoregressive integrated moving average time series have been proposed. They developed a test for unit roots based on autoregression approximation approach. There are two types of ADF Unit Root test models employed within this repository, namely model with intercept only and model with both intercept and trend. The mathematical representation of those models are written as follows.  

1. Model with intercept only
```math
\Delta Z_t = \alpha_0 + \theta_0 Z_{t-1} + \sum_{i = 1}^{p}\theta_i \Delta Z_{t-p} + \varepsilon_t
```  

2. Model with both intercept and trend
```math
\Delta Z_t = \alpha_0 + \theta_0 Z_{t-1} + \alpha_1 t + \sum_{i = 1}^{p}\theta_i \Delta Z_{t-p} + \varepsilon_t
```
where $\Delta Z_t$ represents variables in differenced form, $\alpha_0$ is model's constant term, $\theta_0Z{t-1}$ implies one-lagged variables in level form and its coefficient, $t$ presents trend term of model, $p$ denotes optimal lag length, selected by either AIC or BIC approach, and $\Delta Z_{t-p}$ implies number of lagged 1st difference of variables based on p optimal lag length.  

**Phillips-Perron (PP) Unit Root Test**
PP approach of testing unit roots was pioneered by Peter C. B. Phillips and Pierre Perron within their article published in 1988. They proposed a new method for detecting the presence of unit roots in time-series dataset by implementing non-parametric approach with respect to nuisance parameters and allowing diverse classes of weakly dependent and heterogenous data distribution. One salient feature of this approach is the utilization of Heteroskedasticity and Autocorrelation Consistent (HAC) standard errors, as postulated by Newey and West (1987). Moreover, this unit root test does not employ any optimum lag length, but uses optimal bandwidth instead. The econometric representation of this approach based on Ordinary Least Squares (OLS) regression can be written as follows.  

1. Model with intercept only
```math
\Delta Z_t = \alpha_0 + \gamma_0 Z_{t-1} + \varepsilon_t 
```  

2. Model with both intercept and trend
```math
\Delta Z_t = \alpha_0 + \delta_0 t + \gamma_0 Z_{t-1} + \varepsilon_t
```

### Data
In this repository, I employ several Indonesian economic and financial variables, containing more than 30 variables and are divided into 5 important categories, namely Banking, Financial Markets, Macroeconomic Environment, Monetary, and Payment Systems. Time-series data with monthly frequency are used to test URP of all variables, covering January 2009 up to June 2026 (due to the availability of data, Monetary variables started in January 2010). Further details regarding variables employed and their corresponding definition are available in 06-Appendix file.

### Bibliography
- Dickey, D. A., & Fuller, W. A. (1979). Distribution of the Estimators for Autoregressive Time Series with a Unit Root. _Journal of the American Statistical Association_, 74(366a), 427-431.
- Devpura, N., & Narayan, P. K., & Sharma, S. S. (2019). Structural Instability and Predictability. _Journal of International Financial Markets, Institutions, and Money_, 63, 101145.
- Enders, W. (2015). _Applied Econometric Time Series (4th Edition)_. Danvers: John Wiley & Sons,Inc.
- Jena, P. K., Sharma, R., Dehury, T., and Nayak, S. (2023). Impact of Monetary Policy Transmission on the Demographic in India: A Structural VAR Approach. _Asian Economic Letters_, 4(3), 1-5.
- Newey, W. K., & West, K. D. (1987). A Simple, Positive Semi-Definite, Heteroskedasticity and Autocorrelation Consistent Covariance Matrix. _Econometrica_, 55(3), 703-708.
- Phillips, P. C. B., & Perron, P. (1988). Testing for a Unit Root in Time Series Regression. _Biometrika_, 75(2), 335-346.
- Prabheesh, K. P., & Rahman, R.E. (2019). Monetary Policy Transmission and Credit Cards: Evidence from Indonesia. _Bulletin of Monetary Economics and Banking_, 22(2), 137-162.
- Prabheesh, K. P., Anglingkusumo, R., & Juhro, S. M. (2021). The Dynamics of Global Financial Cycle and Domestic Economic Cycles: Evidence from India and Indonesia. _Economic Modelling_, 94, 831-842.
- Sharma, S. S., Tobing, L., & Azwar, P. (2018). Understanding Indonesia's Macroeconomic Data: What Do We Know and What are the Implications? _Bulletin of Monetary Economics and Banking_, 21(2), 217-250.
- Sharma, S. S. (2019). Which Variables Predict Indonesia's Inflation? _Bulletin of Monetary Economics and Banking_, 22(1), 87-102.
- Sharma, S. S., & Syarifuddin, F. (2019). Determinants of Indonesia's Income Velocity of Money. _Buleltin of Monetary Economics and Banking_, 21(3), 323-342.
