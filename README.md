# Fatal and reported occupational injury rates by establishment size in Japan, 2009-2025: an ecological study of national statistics

Code and data that reproduce Tables 1 and 2 and Appendix Table A2 of the paper from public statistics.

The numerator is the finalized industrial accident statistics of the Ministry of Health, Labour and Welfare, with fatal injuries and reported injuries involving four or more days of absence from work.
The denominator is regular employees from the Economic Census of the Ministry of Internal Affairs and Communications and the Ministry of Economy, Trade and Industry.
Both are tabulated in six establishment size classes (1-9, 10-29, 30-49, 50-99, 100-299 and 300 or more workers).
Between the six benchmark years of the Census (2009, 2012, 2014, 2016, 2021 and 2024) the denominator is interpolated log-linearly, and 2025 carries the 2024 value forward.
The main analysis excludes construction, because the accident statistics record its size as the number of the employer's own workers at the work site, not the size of the establishment.

## Running

Run the two scripts in order from this folder with R (tidyverse, readxl and jsonlite).

```
Rscript 01_fetch.R
Rscript 02_analysis.R
```

| File | Contents |
|---|---|
| `01_fetch.R` | Downloads the raw data into `data/` and writes the inventory `data/manifest.csv`. Files already present are skipped |
| `02_analysis.R` | Builds the panels in `output/` from `data/` and prints Tables 1 and 2, Appendix Table A2 and the figures on construction quoted in the text |

The downloaded data are included in `data/`, so `02_analysis.R` runs on its own.
An e-Stat appId is needed only to download the Census tables again. Put it in `~/.estat_appid` or in the environment variable `ESTAT_APPID`.

## Data

| File | Contents |
|---|---|
| `data/death_YYYY.xls(x)`, `data/injury_YYYY.xls(x)` | Finalized statistics by industry and establishment size (業種・規模), deaths and reported injuries, 2009-2025 |
| `data/*_2020_excovid.xlsx`, `data/*_2021_excovid.xlsx` | The same tables with occupational COVID-19 removed, published for 2020 and 2021 only |
| `data/estat_*_YYYY.rds` | Economic Census responses of the e-Stat API. reg is regular employees, eng persons engaged, est establishments and ind regular employees by industry |
| `data/meta_*.json` | e-Stat class dictionaries (code to name) |
| `data/estat_tables.csv` | Census table ids and the classification codes fixed in each query (such as employment status) |
| `data/manifest.csv` | Source address, retrieval date and MD5 checksum of every file |

## Output

| File | Contents |
|---|---|
| `output/panel_all.csv` | 102 rows of year by size class for all industries, with counts, employee-years and the construction subtotals |
| `output/panel_industry.csv` | Year by industry group by size class, with counts and employee-years. Tables 1 and 2 and Appendix Table A2 are calculated from this panel and `panel_all.csv` |
| `output/jsic_groups.csv` | The industry group of every JSIC major group, and of the minor groups moved to another group (Appendix Table A1) |

Public administration (官公署) is subtracted from the numerator, because the Economic Census covers privately owned establishments only.
The Census tables are those classified by regular-employee size, and regular employees are selected on the employment status axis.
For 2024 the final results (e-Stat 0004040083) are used.
In 2020 and 2021, `deaths` and `reported_injuries` exclude occupational COVID-19.

## Industry groups and adjustment

The accident statistics and the Census are matched at the level of eleven industry groups, following the correspondence table between the industry classification of occupational safety and health statistics and the Japan Standard Industrial Classification (業種区分一覧表, for the 13th revision of JSIC).
The table is not among the public documents of the Ministry of Health, Labour and Welfare, and we used the version published as supplementary material to the Monthly Business Guide, September 2015, by Nihon Horei (https://www.horei.co.jp/linkbg/2015_9bg.pdf).
Construction corresponds to JSIC division D (major groups 06 to 08) in full.

Industry-adjusted rates are calculated by direct standardization, with the employee-years of the industry groups over all size classes together as the standard.

## Sensitivity analyses in Table 2

- Three periods, 2009-2014, 2015-2019 and 2020-2025
- The published counts for 2020 and 2021, which include occupational COVID-19. `deaths_published` and `reported_injuries_published`
- The six benchmark years only, pooled without interpolation
- All industries, with construction included in both the numerator and the denominator

## License

The code is under the MIT license. The statistical tables included follow the terms of use of each ministry.
