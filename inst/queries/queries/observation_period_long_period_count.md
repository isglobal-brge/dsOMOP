---
Group: Observation Period
Name: Long observation period count
ID: observation_period.long_period_count
CDM Version: 5.3+
Mode: aggregate
Author: dsOMOP
---

## Description

Returns the number of distinct persons whose observation period length is at
least a given number of days. Useful for assessing the size of the cohort with
sufficient follow-up time.

Released counts are exact after the distinct-person and whole-table small-cell checks.

## Input

| Parameter | Example | Mandatory | Notes |
|-----------|---------|-----------|-------|
| min_days | 365 | No | Minimum observation period length in days (default 365) |

## Output

| Field | Description |
|-------|-------------|
| n_persons | Number of distinct persons with a period of at least min_days |

## Query

```sql
SELECT COUNT(DISTINCT op.person_id) AS n_persons
FROM @cdm.observation_period op
WHERE DATEDIFF(day, op.observation_period_start_date, op.observation_period_end_date) >= @min_days
  AND EXISTS (SELECT 1 FROM @cdm.person vp WHERE vp.person_id = op.person_id)
```

## Sensitive Fields

n_persons
