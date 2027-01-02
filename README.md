
## Did Medicaid expansion as set forth by the Affordable Care Act (ACA) decrease uninsured rates in among low-income adults?

### Answer: Expansion was associated with a 4.5 point decrease in uninsured rate (95% CI: -7.0 to -1.9)
![Pre-Trend](graphs/trend.png)

![Event Study](graphs/es.png)

## Data
Outcome: % Uninsured, Adults aged 18-64 with income at or below 138% of the federal poverty line  
- US Census Small Area Health Insurance Estimates (SAHIE) 2010-2015
- Expansion: KFF
- 5 states with mid-year expansions were dropped, as SAHIE uninsured rates are yearly; these values would still reflect the half-year before exapnsion


## Method
Differences in differences with state- and year-fixed effects. Assumes parallel trends between expansion and comparison states in order to facilitate inference.


## Results
![Final-Table](tables/table1.png)

## Limitations
Changes in % uninsured reflect an average change across states, counting big and small states as equally important.

The model included states with partially expanded coverage prior to 2014 (DE, DC, MA, NY, VT), which may reduce any additional effects caused by ACA's expansion. Sensitive analysis was conducted on a sample excluding these states, which yielded a decreased change of -6.1 (-8.7, -3.5). 


## How to run
1. Install R and packages: sandwich, lmtest, and gt
2. Run 'get_medicaid_data.R" then 'analysis.R'

## Credits
Inspired by Miller & Wherry (2017)
