# Data Dictionary – Bangkok Climate Dataset

## 1. Dataset Information

| Attribute | Description |
|---|---|
| Dataset name | Bangkok Climate Daily Dataset |
| Location | Bangkok, Thailand |
| Observation period | 1 January 1960 – 30 December 2014 |
| Data frequency | Daily |
| Number of observations | 20,088 |
| Original columns | 5 |
| Missing values | 0 (confirmed during initial validation) |
| Duplicate dates | 0 (confirmed during initial validation) |

## 2. Original Dataset Variables

| Variable | Data type | Unit | Description |
|---|---|---|---|
| `Date` | Date | DD/MM/YYYY | Date of the daily climate observation. |
| `Temp_C` | Numeric | °C | Daily temperature in degrees Celsius. |
| `Rain_mm_day` | Numeric | mm/day | Daily rainfall amount. |
| `Wind_ms` | Numeric | m/s | Daily wind speed. |
| `Humidity_g_kg` | Numeric | g/kg | Daily specific humidity. |

## 3. Derived Variables

| Variable | Data type | Description |
|---|---|---|
| `Year` | Integer | Calendar year extracted from the Date variable. |
| `Month` | Integer | Calendar month extracted from the Date variable. |
| `Season` | Character | Seasonal category assigned according to the month of observation. |

### Seasonal Categories

| Season | Months |
|---|---|
| Southwest Wet | May, June, July, August, September, October |
| Northeast Dry | November, December, January, February |
| Hot | March, April |

## 4. Derived Datasets

| Dataset | Dimensions | Description |
|---|---|---|
| `climate_cleaned.csv` | 20,088 × 8 | Cleaned daily dataset with Year, Month, and Season. |
| `southwest_wet.csv` | 10,120 observations | Daily observations classified as Southwest Wet. |
| `northeast_dry.csv` | 6,613 observations | Daily observations classified as Northeast Dry. |
| `hot_season.csv` | 3,355 observations | Daily observations classified as Hot. |
| `annual_maxima.csv` | 55 × 5 | Annual maximum values for the four climate variables. |

## 5. Annual Maxima Variables

The annual maxima dataset contains one observation per year, representing the maximum recorded value for each climate variable within that calendar year.

| Variable | Description |
|---|---|
| `Year` | Calendar year from 1960 to 2014. |
| `Temp_C` | Annual maximum temperature. |
| `Rain_mm_day` | Annual maximum daily rainfall. |
| `Wind_ms` | Annual maximum daily wind speed. |
| `Humidity_g_kg` | Annual maximum specific humidity. |

## 6. Data Validation

The following checks were performed during data preparation:

| Validation | Result |
|---|---|
| Total daily observations | 20,088 |
| Missing values | 0 |
| Duplicate full records | 0 |
| Duplicate dates | 0 |
| Missing daily dates | 0 |
| Annual maxima observations | 55 |
| Seasonal categories | 3 |

**Note:** The final calendar year, 2014, ends on 30 December in the supplied dataset.

