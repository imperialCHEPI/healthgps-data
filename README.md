# Health-GPS input data

**Author:** Mahima Ghosh

Input files for [Health-GPS](https://github.com/imperialCHEPI/healthgps). A simulation does not read this git branch. It downloads a **release zip of the `data` folder** and checks that zip against the SHA-256 in the run config.

---

## 1. Release zip and hash

Publishing a GitHub release runs `.github/workflows/release.yml`. That job zips the contents of `data/` to `data_<tag>.zip` and writes `sha256sum.txt` beside it. Both files are attached to the release.

`config.json` names that asset and its hash:

```json
"data": {
  "source": "https://github.com/imperialCHEPI/healthgps-data/releases/download/<tag>/data_<tag>.zip",
  "checksum": "<sha256 from sha256sum.txt>"
}
```

`source` is the release URL. `checksum` is the SHA-256 of that zip. Health-GPS downloads the zip, hashes it, and stops if the hash differs. A local directory path can omit `checksum`. A URL or a zip file cannot.

Files committed on a branch are not in a run until a release is published and the config hash is updated to that zip. The Slovenia config uses release `jacardi-Sloveniav3`, asset `slovenia-datav3.zip`. Folders next to `data/`, such as local calculation folders, are outside the zip.

```mermaid
flowchart TD
  Tag[Publish a release tag]
  Zip["Zip the contents of data/ to data_tag.zip"]
  Hash[Write sha256sum.txt]
  Config["config.json data.source and data.checksum"]
  Check{Downloaded hash matches checksum?}
  Load[Read index.json and the CSV folders]
  Stop[Stop before the run]
  Tag --> Zip --> Hash --> Config --> Check
  Check -->|yes| Load
  Check -->|no| Stop
```

## 2. What is inside `data`

`data/index.json` is the map. `data/countries.csv` is the ISO country list. Slovenia is code **705**.

```mermaid
flowchart TD
  Index[index.json]
  Undb[undb population mortality indicators]
  Diseases[diseases one folder per registry id]
  Analysis[analysis disability weights LMS cost]
  Index --> Undb
  Index --> Diseases
  Index --> Analysis
```

| Folder | Files | What a run does with them |
| --- | --- | --- |
| `undb/population` | `P{code}.csv` | Population by age and sex |
| `undb/mortality` | `M{code}.csv` | Deaths by age and sex |
| `undb/indicators` | `Pi{code}.csv` | Births and life expectancy |
| `diseases/{id}` | See the next section | Prevalence and relative risks |
| `analysis` | `disability_weights.csv`, `lms_parameters.csv`, `cost/BoD{code}.csv` | Disability, child growth, cost of disease |

The disease ids a run may name are the `registry` list in `index.json`. An id missing from that list stops the run. `postmi` and `hypertensiveheartdisease` are on that list.

`Scripts to format data/` holds the R and Python scripts that build these CSVs. Those scripts are not inside the release zip.

## 3. One disease folder

```mermaid
flowchart TD
  Folder["diseases/disease_id"]
  Prev["D705.csv prevalence for Slovenia"]
  Cancer["P705/ three parameter files, cancers only"]
  Rf["relative_risk/risk_factor/gender_disease_factor.csv"]
  Dd["relative_risk/disease/source_target.csv"]
  Folder --> Prev
  Folder --> Cancer
  Folder --> Rf
  Folder --> Dd
```

| File | Required when | If it is missing |
| --- | --- | --- |
| `D{code}.csv` | Every disease in the run, for that country | The run stops |
| `P{code}/prevalence_distribution.csv`, `survival_rate_parameters.csv`, `death_weights.csv` | The registry group is `cancer` | The run stops |
| `{gender}_{disease}_{factor}.csv` | A relative risk from a risk factor | That one link is off |
| `{source}_{target}.csv` | A relative risk from another disease | That one link is off |

Relative-risk filenames have no country code. A file in this folder applies to every country that uses the release.

## 4. BMI tables when the run has SBP

Ischaemic heart disease, myocardial infarction, and stroke each keep two BMI files.

| File | Who uses it |
| --- | --- |
| `female_<disease>_bmi.csv` and `male_<disease>_bmi.csv` | Runs with no SBP. FINCH and India. The blood-pressure effect is still inside this table. |
| `female_<disease>_bmi_jacardi.csv` and `male_<disease>_bmi_jacardi.csv` | Ischaemic heart disease, myocardial infarction, and stroke when the run lists SBP. A missing file stops the run. |
| `female_<disease>_sbp.csv` and `male_<disease>_sbp.csv` | The SBP relative risk, read beside BMI. |

```mermaid
flowchart TD
  Sbp{Run lists SBP?}
  Old[Read the original bmi file]
  Probe{bmi_jacardi required for this disease?}
  Direct[Read the bmi_jacardi file]
  Stop[Stop and name the missing file]
  Store[Use it as the BMI relative risk]
  Sbp -->|no| Old --> Store
  Sbp -->|yes| Probe
  Probe -->|no| Old --> Store
  Probe -->|yes| Direct
  Direct -->|file present| Store
  Direct -->|file missing| Stop
```

Other diseases have one BMI file. Liver cancer is one of those, and its BMI file matches the general GBD table.

The myocardial relative risk for people with ischaemic heart disease is one file:

- `diseases/myocardial/relative_risk/disease/myocardial_ischemicheartdisease.csv`

There is no `postmi` disease and no `myocardial_postmi.csv`. Myocardial `D705.csv` has prevalence 0. IHD `D705.csv` is the GBD start stock. Slovenia prevalence for the diseases in the Slovenia config is `D705.csv`. The three cancers also have `P705/`. `livercancer_alzheimer.csv` and `livercancer_osteoarthritiship.csv` include age 110. The age-by-sex working table and the band check stay in the Slovenia example folder, not in this zip.

**Author:** Mahima Ghosh
