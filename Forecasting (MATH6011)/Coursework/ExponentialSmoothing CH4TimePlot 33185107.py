import os
import pandas as pd
import numpy as np
import matplotlib
import seaborn as sns
import matplotlib.pyplot as plt
from statsmodels.tsa.api import ExponentialSmoothing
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

#==============================================================================
#Importing datasets as pandas series.

#Anomaly series
df1 = pd.read_excel("Data_33185107.xlsx", index_col=0, sheet_name="MSTA",usecols=[0, 1]).dropna()
df1.index = pd.to_datetime(df1.index, format="%Y-%m")
series1 = df1.iloc[:, 0]

#CH4
df2 = pd.read_excel("Data_33185107.xlsx", index_col=0, sheet_name="CH4",usecols=[0, 1]).dropna()
df2.index = pd.to_datetime(df2.index, format="%Y-%m")
series2 = df2.iloc[:, 0]

#GMAF
df3 = pd.read_excel("Data_33185107.xlsx", index_col=0, sheet_name="GMAF",usecols=[0, 1]).dropna()
df3.index = pd.to_datetime(df3.index, format="%Y-%m")
series3 = df3.iloc[:, 0]

#ET12
df4 = pd.read_excel("Data_33185107.xlsx", index_col=0, sheet_name="ET12",usecols=[0, 1]).dropna()
df4.index = pd.to_datetime(df4.index, format="%Y-%m")
series4 = df4.iloc[:, 0]

#==============================================================================
#Seasonal plots function.
def seasonal_plots(series, show_legend=False, title="NEED TITLE", xlabel="Month", ylabel="NEED LABEL", ax=None):
    """
    Parameters
    ----------
    series : TYPE
        DESCRIPTION.
    show_legend : TYPE, optional
        DESCRIPTION. The default is False.
    title : TYPE, optional
        DESCRIPTION. The default is "NEED TITLE".
    xlabel : TYPE, optional
        DESCRIPTION. The default is "Month".
    ylabel : TYPE, optional
        DESCRIPTION. The default is "NEED LABEL".
    ax : TYPE, optional
        DESCRIPTION. The default is None.

    Returns
    -------
    ax : TYPE
        DESCRIPTION.

    """
    seasonal_data = pd.DataFrame(index=np.arange(1, 13), columns=np.unique(series.index.year))

    for year in np.unique(series.index.year):
        values = series[series.index.year == year]
        seasonal_data.loc[values.index.month, year] = values.values

    if ax is None:
        ax = seasonal_data.plot(title=title, xlabel=xlabel, ylabel=ylabel)
    else:
        seasonal_data.plot(ax=ax, title=title, xlabel=xlabel, ylabel=ylabel)

    if not show_legend:
        ax.get_legend().remove()

    return ax


#==============================================================================
#Time and seasonal plots for each series.

#msta
fig, axes = plt.subplots(3, 1, figsize=(10, 10))
series1.plot(ax=axes[0], title="MSTA Time Plot (Full Series)", xlabel="Year", ylabel="Temperature (Celsius)")
axes[0].grid(True)
series1["1970-01-01":].plot(ax=axes[1], title="MSTA Time Plot (1970 onwards)", xlabel="Year", ylabel="Temperature (Celsius)")
axes[1].grid(True)
seasonal_plots(series1["1970-01-01":], title="MSTA Seasonal Plot (1970 onwards)", ylabel="Temperature (Celsius)", ax=axes[2])
plt.tight_layout()
plt.show()

#ch4
fig, axes = plt.subplots(2, 1, figsize=(10, 10))
series2.plot(ax=axes[0], title="CH4 Time Plot", xlabel="Year", ylabel="Methane concentration (parts per billion)")
axes[0].grid(True)
seasonal_plots(series2, title="CH4 Seasonal Plot", ylabel="Methane concentration (parts per billion)", ax=axes[1])
plt.tight_layout()
plt.show()

#gmaf
fig, axes = plt.subplots(2, 1, figsize=(10, 10))
series3.plot(ax=axes[0], title="GMAF Time Plot", xlabel="Year", ylabel="UK Visits Abroad (thousands)")
axes[0].grid(True)
seasonal_plots(series3, title="GMAF Seasonal Plot", ylabel="UK Visits Abroad (thousands)", ax=axes[1]) 
plt.tight_layout()
plt.show()

#et12
fig, axes = plt.subplots(2, 1, figsize=(10, 10))
series4.plot(ax=axes[0], title="ET12 Time Plot", xlabel="Year", ylabel="Energy Consumption in oil equivalent (Mtoe)")
axes[0].grid(True)
seasonal_plots(series4, title="ET12 Seasonal Plot", ylabel="Energy Consumption in oil equivalent (Mtoe)", ax=axes[1])
plt.tight_layout()
plt.show()

#==============================================================================
#Forecasting step.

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
    #Calc residuals
    residuals = actual - forecast
    #Calc error metrics
    ME = np.mean(residuals)
    MAE = np.mean(np.abs(residuals))
    MSE = np.mean(residuals**2)
    MPE = np.mean((residuals / actual.squeeze()) * 100)
    MAPE = np.mean(np.abs(residuals / actual.squeeze()) * 100)

    #Create dataframe to ouput metrics
    error_metrics = pd.DataFrame({
        "Error Metric": ["ME", "MAE", "MSE", "MPE", "MAPE"],
        "Value": [ME, MAE, MSE, MPE, MAPE]
    })
    
    print(f"\nPerformance Metrics for {series_name}:\n", error_metrics)

    return error_metrics


def forecast_plot(series, fit, forecast_length, title="NEED LABEL", xlabel="Year", ylabel="NEED LABEL"):
    """
    Parameters
    ----------
    series : TYPE
        DESCRIPTION.
    fit : TYPE
        DESCRIPTION.
    forecast_length : TYPE
        DESCRIPTION.
    title : TYPE, optional
        DESCRIPTION. The default is "NEED LABEL".
    xlabel : TYPE, optional
        DESCRIPTION. The default is "Year".
    ylabel : TYPE, optional
        DESCRIPTION. The default is "NEED LABEL".

    Returns
    -------
    fitted_series : TYPE
        DESCRIPTION.

    """
    fcast = fit.forecast(forecast_length).rename("Forecast")
    fitted_series = pd.concat([fit.fittedvalues, fcast])
    
    #Plot series, fitted and forecast.
    fig, ax = plt.subplots(1, 1, figsize=(10, 5))
    fit.fittedvalues.plot(color="black",ax=ax, label="Fitted Values", lw=2)
    fcast.plot(ax=ax, label="Forecast", color="red")
    series.plot(color="orange",ax=ax, label="Original Series", lw=1)
    ax.set_title(title)
    plt.legend()
    plt.xlabel(xlabel)
    plt.ylabel(ylabel)
    plt.tight_layout()
    plt.show()
    
    return fitted_series


#//////////////////////////////////////////////////////////////////////////////
#Fitting holt/holt-winters model for each series and calling metric function to evalute each model.
#/////Anomaly Series/////
#Specifying specific starting date
series1_1970 = series1.loc["1970-01-01":"2025-01-01"]
fit1 = Holt(series1_1970, exponential=False).fit(optimized=True)
forecast_plot(series1_1970, fit1, 11, title="MSTA Forecast Plot (Holt Linear Trend Model)", ylabel="Temperature (Celsius)")
evaluate_forecast(series1_1970, fit1.fittedvalues["1980-01-01":], "Anomaly Series")


#/////CH4/////
fit2 = ExponentialSmoothing(series2, seasonal_periods=12, trend="mul", seasonal="add", damped_trend=False).fit()
forecast_plot(series2, fit2, 15,title="CH4 Forecast Plot (Holt-Winters Model | Trend = Mul, Seasonality = Add)", xlabel="Year", ylabel="Methane concentration (parts per billion)")
evaluate_forecast(series2, fit2.fittedvalues, "CH4 Series")

#/////GMAF///// (COVID FORECAST)
series3_upto_2020 = series3.loc[:"2020-01-01"]
fit3 = ExponentialSmoothing(series3_upto_2020, seasonal_periods=12, trend="add", seasonal="mul", damped_trend=False).fit()
forecast_plot(series3_upto_2020, fit3, 36,title="Pre-Covid GMAF Forecast Plot (Holt-Winters Model | Trend = Add, Seasonality = Mul)", xlabel="Year", ylabel="UK Visits Abroad (thousands)")
evaluate_forecast(series3_upto_2020, fit3.fittedvalues, "GMAF Series forecast covid only")

#/////ET12/////
fit4 = ExponentialSmoothing(series4, seasonal_periods=12, trend="add", seasonal="mul", damped_trend=False).fit()
forecast_plot(series4, fit4, 12, title="ET12 Forecast Plot (Holt-Winters Model | Trend = Add, Seasonality = Mul)", xlabel="Year", ylabel="Energy Consumption in oil equivalent (Mtoe)")
evaluate_forecast(series4, fit4.fittedvalues, "ET12 Series")

######CODE TO STORE FORECASTED SERIES/////////
#Merge fitted values with forecasted values
fitted_series1 = pd.concat([fit1.fittedvalues, fit1.forecast(11)])
fitted_series2 = pd.concat([fit2.fittedvalues, fit2.forecast(15)])
fitted_series3 = pd.concat([fit3.fittedvalues, fit3.forecast(35)]) #forecast covid period 2020 - 2022-12 GMAF
fitted_series4 = pd.concat([fit4.fittedvalues, fit4.forecast(12)])

#/////GMAF POST COVID///// (THIS IS THE ACTUAL FUTURE FORECAST FOR GMAF)
series3_2023 = series3.loc["2023-01-01":"2023-12-01"]
fitted_series3 = pd.concat([fitted_series3, series3_2023])

fit31 = ExponentialSmoothing(fitted_series3, seasonal_periods=12, trend='add', seasonal='mul', damped_trend=False).fit()
forecast_plot(fitted_series3, fit31, 24,title="Post-Covid GMAF Forecast Plot (Holt-Winters Model | Trend = Add, Seasonality = Mul)", xlabel="Year", ylabel="UK Visits Abroad (thousands)")
evaluate_forecast(fitted_series3, fit31.fittedvalues, "GMAF Series Post Covid")
fitted_series31 = pd.concat([fit31.fittedvalues, fit31.forecast(24)]) #forecast normally GMAF


#//////////////////////////////////////////////////////////////////////////////
#Specialised plot for GMAF due to double forecasting.
#GMAF plot for report purposes only showing forecast for covid anomaly and forecast until dec 2025.
forecast = fit31.forecast(steps=(pd.to_datetime("2025-12-01") - series3.index[-1]).days // 30 + 1)
fitted_values = fit31.fittedvalues.copy()
pre_covid_forecast = fitted_values["2020-01-01":"2023-01-01"]
fig, ax = plt.subplots(1, 1, figsize=(10, 5))
series3.plot(ax=ax, label="Original Series", color="orange", linewidth=2, zorder=1)
fitted_values.plot(ax=ax, label="Fitted (Post-COVID Model)", color="black", linestyle="-", linewidth=1, zorder=2)
pre_covid_forecast.plot(ax=ax, label="COVID Forecast (COVID Model)", color="green", linestyle="--", linewidth=1, zorder=3)
forecast.plot(ax=ax, label="Forecast (Post-COVID Model)", color="red", linestyle="-", linewidth=1, zorder=4)
ax.set_title("GMAF Forecast Plot (Holt-Winters Model | Trend = Add, Seasonality = Mul)")
ax.set_xlabel("Year")
ax.set_ylabel("UK Visits Abroad (thousands)")
ax.legend()
ax.grid(True)
plt.tight_layout()
plt.show()



#//////////////////////////////////////////////////////////////////////////////
#CODE TO EXPORT THE SERIES TO SEPERATE FILES (THIS IS FOR THE REGRESSION PART)
#Combine all fitted series into a DataFrame
df_fitted_series = pd.DataFrame({
    "Anomaly Series": fitted_series1,
    "CH4 Series": fitted_series2,
    "GMAF Series upto 2023": fitted_series3,
    "GMAF Series with covid period forecasted upto 2025 Dec": fitted_series31,
    "ET12 Series": fitted_series4
})

#Append fitted values
merged_series2 = pd.concat([series2, fitted_series2["2024-10-01":]])
merged_series3 = pd.concat([series3, fitted_series31["2024-01-01":]])
merged_series4 = pd.concat([series4, fitted_series4["2025-01-01":]])

#export to spreadsheet
with pd.ExcelWriter("Data_33185107.xlsx", engine="openpyxl", mode="a", if_sheet_exists="overlay") as writer:
    merged_series2.to_frame(name="CH4 Forecast").to_excel(writer, sheet_name="CH4", startrow=0, startcol=2)
    merged_series3.to_frame(name="GMAF Forecast").to_excel(writer, sheet_name="GMAF", startrow=0, startcol=2)
    merged_series4.to_frame(name="ET12 Forecast").to_excel(writer, sheet_name="ET12", startrow=0, startcol=2)





































