# Analytical dataset (Afrobarometer Zimbabwe Round 10)

One row per analytical respondent; 1,079 rows. Harmonised analytical sample from the public survey. `id` is a sequential study identifier; `district_id` is a numerical administrative district identifier in the export, not a verified sampling-unit ID.

| Field | Definition / coding |
|---|---|
| id | Sequential analytical record identifier |
| age | Age in years, 18–64 |
| sex | 1 = man, 2 = woman |
| education | Survey education code (original numeric coding retained) |
| education_group | None or informal; Primary; Secondary; Post-secondary |
| residence | 1 = urban; 2 = rural |
| region | Original province code |
| employment | Full-time paid; Part-time paid; No paid job, seeking; No paid job, not seeking |
| weight | Household-adjusted within-country survey weight (WITHINWT_HH) |
| food | Q7A: shortage of enough food |
| water | Q7B: shortage of clean water |
| medical | Q7C: shortage of medicines or medical treatment |
| fuel | Q7D: shortage of cooking fuel |
| cash | Q7E: shortage of cash income; one missing response |
| piped | EA_SVC_B: local piped-water system present, 1 = yes, 0 = no |
| clinic | EA_FAC_D: local health clinic present, 1 = yes, 0 = no |
| district_id | Anonymised administrative district identifier, 74 distinct identifiers |

The five shortage variables use 0 = never; 1 = once or twice; 2 = several times; 3 = many times; 4 = always, during the preceding year. Primary frequent shortage is 3–4. Broader sensitivity is 2–4. Cash is not counted in the four-domain deprivation breadth. The model pools none/informal and primary education and centres age at 40, scaled per ten years. Group sample counts and data completeness are checked at runtime. Original full release, variable labels and design documents: https://www.afrobarometer.org/survey-resource/zimbabwe-round-10-data-2024/.
