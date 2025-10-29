import pandas as pd
import matplotlib
import seaborn as sns
import matplotlib.pyplot as plt
import os
import numpy as np
import statsmodels.api as sm
from statsmodels.graphics.tsaplots import plot_acf, plot_pacf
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
#Anomaly series
df1 = pd.read_excel("Data_33185107.xlsx", index_col=0, sheet_name="MSTA",usecols=[0, 1]).dropna()
df1.index = pd.to_datetime(df1.index, format="%Y-%m")
series = df1.iloc[:, 0]
series = series.loc["1970-01-01":]

#//////////////////////////////////////////////////////////////////////////////
#ACF and PACF plots before any differencing.
fig, ax = plt.subplots(2, 1, figsize=(10, 5))
plot_acf(series, title="ACF of MSTA Time Series", lags=30, ax=ax[0], zero=False)
plot_pacf(series, title="PACF of MSTA Time Series", lags=30, ax=ax[1], zero=False)
plt.tight_layout()
plt.show()
###EVIDENTLY SERIES IS NOT STATIONARY ACCORDING TO ACF AND PACF.

#//////////////////////////////////////////////////////////////////////////////
#1st Order differencing ACF and PACF plots.

#Create 1st difference
X = series.values
diff = list()
for i in range(1, len(X)):
	value = X[i] - X[i - 1]
	diff.append(value)
    
fig, ax = plt.subplots(3, 1, figsize=(10, 7))
ax[0].plot(diff)
ax[0].set_title("MSTA Time plot | 1st Order Differencing")
plot_acf(diff, title="ACF of MSTA | 1st Order Differencing", lags=30, ax=ax[1], zero=False)
plot_pacf(diff, title="PACF of MSTA | 1st Order Differencing", lags=30, ax=ax[2], zero= False)
plt.tight_layout()
plt.show()
###TIME SERIES IS NOW STATIONARY IN TREND, SEASONALITY AND CONSTANT VARIANCE.

#//////////////////////////////////////////////////////////////////////////////
#Function for finding performance metrics.
def evaluate_forecast(actual, forecast, series_name="Time Series Model"):
    """
    Parameters
    ----------
    actual : TYPE
        DESCRIPTION.
    forecast : TYPE
        DESCRIPTION.
    series_name : TYPE, optional
        DESCRIPTION. The default is "Time Series Model".

    Returns
    -------
    error_metrics : TYPE
        DESCRIPTION.

    """
    #Calculate residuals
    residuals = actual - forecast
    #Calculate error metrics
    ME = np.mean(residuals)
    MAE = np.mean(np.abs(residuals))
    MSE = np.mean(residuals**2)
    MPE = np.mean((residuals / actual.squeeze()) * 100)
    MAPE = np.mean(np.abs(residuals / actual.squeeze()) * 100)

    #DataFrame to display results
    error_metrics = pd.DataFrame({
        "Error Metric": ["ME", "MAE", "MSE", "MPE", "MAPE"],
        "Value": [ME, MAE, MSE, MPE, MAPE]
    })
    
    print(f"\nPerformance Metrics for {series_name}:\n", error_metrics)

    return error_metrics
#//////////////////////////////////////////////////////////////////////////////
#Fit arima model and forecast function.
def fit_arima_forecast(series, order, start_date, forecast_steps=11):
    """
    

    Parameters
    ----------
    series : TYPE
        DESCRIPTION.
    order : TYPE
        DESCRIPTION.
    start_date : TYPE
        DESCRIPTION.
    forecast_steps : TYPE, optional
        DESCRIPTION. The default is 11.

    Returns
    -------
    results : TYPE
        DESCRIPTION.

    """
    model = sm.tsa.SARIMAX(series, order=order)
    results = model.fit(disp=False)
    print(results.summary())

    #One-step-ahead predictions starting from start_date
    pred = results.get_prediction(start=pd.to_datetime(start_date), dynamic=False)
    pred_ci = pred.conf_int()

    #Multi-step forecast beyond the dataset
    pred_uc = results.get_forecast(steps=forecast_steps)
    pred_ci_uc = pred_uc.conf_int()

    #Residuals Analysis (ACF & PACF)
    fig, ax = plt.subplots(2, 1, figsize=(10, 5))
    residuals = results.resid
    plot_acf(residuals, ax=ax[0], lags=30, zero=False)
    ax[0].set_title(f"ARIMA{order} - ACF of Residuals")
    plot_pacf(residuals, ax=ax[1], lags=30, zero=False)
    ax[1].set_title(f"ARIMA{order} - PACF of Residuals")
    plt.tight_layout()
    plt.show()

    #Diagnostic Plots
    fig = results.plot_diagnostics(figsize=(10, 10))
    ax_residuals = fig.axes[0]
    for line in ax_residuals.get_lines():
        line.set_color("tab:blue")
    plt.show()
    fig, ax = plt.subplots(figsize=(10, 5))
    series.plot(ax=ax, label="Original Data", color="tab:blue", xlabel="Year", ylabel="Temperature (Celsius)")
    pred.predicted_mean.plot(ax=ax, label="One-step-ahead Forecast", color="orange")
    ax.fill_between(pred_ci.index, pred_ci.iloc[:, 0], pred_ci.iloc[:, 1], color="gray", alpha=0.2)
    pred_uc.predicted_mean.plot(ax=ax, label="Future Forecast", color="green")
    ax.fill_between(pred_ci_uc.index, pred_ci_uc.iloc[:, 0], pred_ci_uc.iloc[:, 1], color='k', alpha=0.25)
    ax.set_title(f"ARIMA{order} - Future Forecast with 95% Confidence Intervals")
    ax.legend()
    plt.tight_layout()
    plt.show()
    
    evaluate_forecast(series, pred.predicted_mean, series_name="ARIMA" + str(order))
    
    return results

#//////////////////////////////////////////////////////////////////////////////
#Testing ARIMA models.

fit_arima_forecast(series, (0, 1, 1), "1980-01-01", 11)
fit_arima_forecast(series, (1, 1, 1), "1980-01-01", 11)
fit_arima_forecast(series, (2, 1, 2), "1980-01-01", 11)  ##Best
fit_arima_forecast(series, (1, 1, 2), "1980-01-01", 11)
fit_arima_forecast(series, (3, 1, 1), "1980-01-01", 11)
fit_arima_forecast(series, (3, 1, 2), "1980-01-01", 11)




















