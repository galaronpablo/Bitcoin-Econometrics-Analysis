# ₿ Bitcoin, Nasdaq & FED: An Econometric Analysis

<div align="left">
  <img src="https://www.r-project.org/logo/Rlogo.svg" height="50" alt="R Logo" style="margin-right: 20px;"/>
  <img src="https://upload.wikimedia.org/wikipedia/commons/4/46/Bitcoin.svg" height="50" alt="Bitcoin Logo" style="margin-right: 20px;"/>
  <img src="https://upload.wikimedia.org/wikipedia/commons/8/87/Nasdaq_Logo.svg" height="40" alt="Nasdaq Logo" />
</div>
<br/>

**Subject:** Econometrics for Data Science / Econometría para la Ciencia de Datos


**Tools:** R, Tseries, Forecast, AER (Applied Econometrics with R)


**Focus:** Time Series, Cointegration, Endogeneity & Forecasting

## 👥 Authors
Project developed by:
* **Pablo Galarón Mateo**
* **Adolfo Alarcón Martínez**

---

Is Bitcoin a "safe haven" or just another tech asset? This project investigates the relationship between **Bitcoin (BTC)**, the **Nasdaq Composite**, and the **FED interest rates** from 2015 to 2025.

Using advanced econometric techniques, we tested if Bitcoin moves independently or if it is strictly tied to global liquidity and traditional tech markets.

### 🛠️ What we did
* **Stationarity & Integration:** Conducted Augmented Dickey-Fuller (ADF) tests, discovering that the series are non-stationary in levels but stationary in first differences ($I(1)$).
* **Cointegration:** Used the **Engle-Granger test** to find a long-term equilibrium relationship between Bitcoin and the Nasdaq.
* **Predictive Modeling:** Built **ARIMA** and **ARIMAX** models, proving that incorporating external variables (Nasdaq/FED) significantly improves price forecasting.
* **Endogeneity (2SLS):** Addressed potential bias in the Nasdaq variable using **Instrumental Variables (2SLS)** and verified the results with the Wu-Hausman test.



### 💡 Key Findings
* **The "Digital Gold" Myth:** Bitcoin is NOT a safe haven; it shows a clear and strong correlation with the Nasdaq.
* **FED's Influence:** Low interest rates act as a liquidity fuel for BTC, while hikes tend to cool down its growth.
* **Model Accuracy:** The ARIMAX model reduced the error (RMSE) and improved information criteria (AIC/BIC) compared to a simple ARIMA.

### 📂 Files in this repo
* `📄 Bitcoin_Econometría_...pdf`: The full 25-page econometric research paper.
* `📊 Presentación_Bitcoin_...pdf`: Summary presentation of the methodology and results.
* `⚙️ Script_Bitcoin_...R`: The complete R script including data download from Yahoo Finance and all statistical tests.

---

¿Es el Bitcoin un "activo refugio" o simplemente otro activo tecnológico? Este proyecto investiga la relación entre el **Bitcoin (BTC)**, el **Nasdaq Composite** y los **tipos de interés de la FED** entre 2015 y 2025.

Utilizando técnicas econométricas avanzadas, probamos si el Bitcoin se mueve de forma independiente o si está estrictamente ligado a la liquidez global y a los mercados tecnológicos tradicionales.

### 🛠️ Qué hicimos
* **Estacionariedad e Integración:** Realizamos tests de Dickey-Fuller Aumentado (ADF), descubriendo que las series son no estacionarias en niveles pero estacionarias en primeras diferencias ($I(1)$).
* **Cointegración:** Aplicamos el **test de Engle-Granger** para encontrar una relación de equilibrio a largo plazo entre el Bitcoin y el Nasdaq.
* **Modelado Predictivo:** Construimos modelos **ARIMA** y **ARIMAX**, demostrando que incluir variables externas (Nasdaq/FED) mejora significativamente la predicción de precios.
* **Endogeneidad (2SLS):** Corregimos el posible sesgo de la variable Nasdaq mediante **Variables Instrumentales (MCO en dos etapas)** y verificamos la validez con el test de Wu-Hausman.

### 💡 Conclusiones Principales
* **El Mito del Oro Digital:** El Bitcoin NO es un activo refugio independiente; muestra una correlación clara y fuerte con el Nasdaq.
* **Influencia de la FED:** Los tipos bajos actúan como combustible de liquidez para BTC, mientras que las subidas tienden a enfriar su crecimiento.
* **Precisión del Modelo:** El modelo ARIMAX redujo el error (RMSE) y mejoró los criterios de información (AIC/BIC) frente a un ARIMA simple.

### 📂 Archivos en este repo
* `📄 Bitcoin_Econometría_...pdf`: Informe completo de investigación econométrica.
* `📊 Presentación_Bitcoin_...pdf`: Presentación resumen con metodología y resultados.
* `⚙️ Script_Bitcoin_...R`: Script de R completo con la descarga de datos de Yahoo Finance y todos los contrastes.
