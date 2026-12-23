# REDCap (Step 1)

## How to download CSVs from REDCap

1. In REDCap, go to **Data Dictionary → Codebook**, expand the **Instruments** dropdown.
2. Go to **Data Export**, click **Make Custom Selections**.
3. Select the instrument + event pair from the table below, export as `.csv`, and rename the file.

| Filename   | Instrument                                         | Event(s)              |
|------------|----------------------------------------------------|-----------------------|
| base.csv   | Babys Baseline Data Form                           | Baseline              |
| prnt.csv   | Parental Baseline Data Form                        | Baseline              |
| resp.csv   | Daily Respiratory Data Form 19 Weeks               | week_1 … week_19     |
| meds.csv   | Medication Categories Form X190                    | ongoing_or_anytime    |
| brea.csv   | Early Brain Imaging Form                           | Early HUS             |
| brla.csv   | Late Brain Imaging Form                            | Late HUS/MRI          |
| dscg.csv   | Discharge From Hospital Form To Be Completed At St | crm__chart_review     |
| outc.csv   | Results Form - LDCC Only                           | crm__chart_review     |
| died.csv   | Record of Death Form                               | crm__chart_review     |
| exit.csv   | Study Exit Form                                    | crm__chart_review     |
| ques.csv   | Biorepository Questionnaires 52 Week Visit         | 52 weeks              |

Place all downloaded CSVs into `redcap/data/`.
