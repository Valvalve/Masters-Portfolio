import os
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns
import statsmodels.api as sm
from statsmodels.graphics.tsaplots import plot_acf, plot_pacf
from statsmodels.formula.api import ols
from statsmodels.tsa.api import Holt
sns.set_style("whitegrid")

#Automatically setting working directory
working_dir = os.path.dirname(os.path.realpath(__file__))
os.chdir(working_dir)
print("Now working in:", os.getcwd())

#Global font size
plt.rcParams.update({
    "font.size": 16,
    "axes.titlesize": 16,
    "axes.labelsize": 16,
    "xtick.labelsize": 16,
    "ytick.labelsize": 16
})

#//////////////////////////////////////////////////////////////////////////////
#Reading in series with forecasts done for series 2-4 (excluding anomaly) and trimming series to match shortest series for regression.

#MSTA series
df1 = pd.read_excel("Data_33185107.xlsx", index_col=0, sheet_name="MSTA",usecols=[0, 1]).dropna()
df1.index = pd.to_datetime(df1.index, format="%Y-%m")
series1 = df1.iloc[:, 0]
series1 = series1.loc["1995-01-01":"2025-01-01"]

#CH4
df2 = pd.read_excel("Data_33185107.xlsx", index_col=0, sheet_name="CH4",usecols=[2, 3]).dropna()
df2.index = pd.to_datetime(df2.index, format="%Y-%m")
series2 = df2.iloc[:, 0]
series21 = series2
series2 = series2.loc["1995-01-01":"2025-01-01"]

#GMAF
df3 = pd.read_excel("Data_33185107.xlsx", index_col=0, sheet_name="GMAF",usecols=[2, 3]).dropna()
df3.index = pd.to_datetime(df3.index, format="%Y-%m")
series3 = df3.iloc[:, 0]
series31 = series3
series3 = series3.loc["1995-01-01":"2025-01-01"]

#ET12
df4 = pd.read_excel("Data_33185107.xlsx", index_col=0, sheet_name="ET12",usecols=[2, 3]).dropna()
df4.index = pd.to_datetime(df4.index, format="%Y-%m")
series4 = df4.iloc[:, 0]
series41 = series4
series4 = series4.loc["1995-01-01":"2025-01-01"]



#//////////////////////////////////////////////////////////////////////////////
#Creating a DataFrame that combines all time series
series = pd.DataFrame({
    "ANOMALY": series1,
    "CH4": series2,
    "GMAF": series3,
    "ET12": series4,
    "GMAF_log": np.log(series3)
})


#//////////////Correlation check
pd.plotting.scatter_matrix(series, figsize=(10, 10))
plt.show()
CorrelationMatrix = series.corr()
print(CorrelationMatrix)


#///////////////Fitting models
model0 = ols("ANOMALY ~ 1", data=series).fit()
print("### Model 0: ANOMALY ~ 1 ###")
print(model0.summary())

model1 = ols("ANOMALY ~ CH4", data=series).fit()
print("### Model 1: ANOMALY ~ CH4 ###")
print(model1.summary())

model2 = ols("ANOMALY ~ CH4 + GMAF", data=series).fit()
print("\n### Model 2: ANOMALY ~ CH4 + GMAF ###")
print(model2.summary())

model3 = ols("ANOMALY ~ CH4 + GMAF", data=series).fit()
print("\n### Model 3: ANOMALY ~ CH4 + ET12 ###")
print(model3.summary())

model4 = ols("ANOMALY ~ CH4 + GMAF + ET12", data=series).fit()
print("\n### Model 4: ANOMALY ~ CH4 + GMAF + ET12 ###")
print(model4.summary())

model5 = ols("ANOMALY ~ CH4 + GMAF*ET12", data=series).fit()
print("\n### Model 5: ANOMALY ~ CH4 + GMAF*ET12 ###")
print(model5.summary())

model6 = ols("ANOMALY ~ CH4 + GMAF:ET12", data=series).fit()
print("\n### Model 6: ANOMALY ~ CH4 + GMAF:ET12 ###")
print(model6.summary())
    
model7 = ols("ANOMALY ~ CH4 + GMAF_log*ET12", data=series).fit()
print("\n### Model 7: ANOMALY ~ CH4 + GMAF_log*ET12 ###")
print(model7.summary())

model8 = ols("ANOMALY ~ CH4 + GMAF_log*ET12 + CH4*ET12", data=series).fit()
print("\n### Model 8: ANOMALY ~ CH4 + GMAF_log*ET12 + CH4*ET12 ###")
print(model8.summary())

#########BEST MODEL IN TERMS OF AIC
series["Time"] = np.arange(len(series))
formula = "ANOMALY ~ CH4 + GMAF_log * ET12 + Time"
model9 = ols(formula, data=series).fit()
print(model9.summary())


#//////////////////////////////////////////////////////////////////////////////
#ANOMALY Forecast
series["Time"] = np.arange(len(series))
formula = "ANOMALY ~ CH4 + GMAF_log * ET12 + Time"

#Fit Model 9
results = ols(formula, data=series).fit()
print(results.summary())

#Extract Model 9 coefficients
b0 = results.params.Intercept
b1 = results.params.CH4
b2 = results.params.GMAF_log
b3 = results.params.ET12
b4 = results.params.loc["GMAF_log:ET12"]
b5 = results.params.Time

#Compute fitted values for historical data
num_hist = len(series)
F = np.zeros(num_hist)

for i in range(num_hist):
    F[i] = (
        b0 + series["CH4"].iloc[i] * b1
        + series["GMAF_log"].iloc[i] * b2
        + series["ET12"].iloc[i] * b3
        + series["GMAF_log"].iloc[i] * series["ET12"].iloc[i] * b4
        + series["Time"].iloc[i] * b5
    )

#Load forecast values for 2025
v1 = series21.loc["2025-02-01":"2025-12-01"]
v2 = series31.loc["2025-02-01":"2025-12-01"]
v2 = np.log(v2)
v3 = series41.loc["2025-02-01":"2025-12-01"]

#Generate Time values for forecasted period
time_forecast = np.arange(num_hist, num_hist + len(v1))

#Compute Forecasted Values (E)
E = np.zeros(len(v1))
for i in range(len(v1)):
    E[i] = (
        b0 + v1.iloc[i] * b1
        + v2.iloc[i] * b2
        + v3.iloc[i] * b3
        + v2.iloc[i] * v3.iloc[i] * b4
        + time_forecast[i] * b5
    )

#Compute Confidence Intervals
Error = series["ANOMALY"] - F
MSE = np.mean(Error ** 2)
z = 1.282  #80% confidence interval

LowerE = E - z * np.sqrt(MSE)
UpperE = E + z * np.sqrt(MSE)

#Plot Actual, Fitted, and Forecasted values
plt.figure(figsize=(10, 5))
plt.plot(series.index, series["ANOMALY"], color="black", label="Original Series", lw=2)
plt.plot(series.index, F, label="Fitted Values", lw=1, color="orange")
plt.plot(v1.index, E, color="red", label="Forecast")
plt.fill_between(v1.index, LowerE, UpperE, color='b', alpha=0.2, label="80% Confidence Interval")
plt.legend()
plt.xlabel("Year")
plt.ylabel("Temperature (Celsius)")
plt.title("Regression Forecast for MSTA | Model: MSTA ~ CH4 + GMAF_log * ET12 + Time")
plt.grid(True)
plt.show()

#//////////////////////////////////////////////////////////////////////////////
#Diagnostic plots for linear regression.
def regression_diagnostics(model):
    """
    

    Parameters
    ----------
    model : TYPE
        DESCRIPTION.

    Returns
    -------
    None.

    """
    residuals = model.resid
    fitted_values = model.fittedvalues

    fig, axes = plt.subplots(2, 2, figsize=(10, 10))

    #ACF & PACF for Residuals
    plot_acf(residuals, lags=30, ax=axes[0, 0])
    axes[0, 0].set_title("ACF of Residuals")

    plot_pacf(residuals, lags=30, ax=axes[0, 1])
    axes[0, 1].set_title("PACF of Residuals")

    #Residuals vs Fitted
    axes[1, 0].scatter(fitted_values, residuals, edgecolor='k', alpha=0.7)
    axes[1, 0].axhline(y=0, color='r', linestyle='--')
    axes[1, 0].set_title("Residuals vs Fitted Values")
    axes[1, 0].set_xlabel("Fitted Values")
    axes[1, 0].set_ylabel("Residuals")

    #Histogram & Q-Q Plot
    sm.qqplot(residuals, line='45', fit=True, ax=axes[1, 1])
    axes[1, 1].set_title("Q-Q Plot of Residuals")

    plt.tight_layout()
    plt.show()

regression_diagnostics(model9)










































