# =============================================================
# Block 1 -- Organise and Query Data (Weeks 1-4)
# The exercise statements and the loader (cargar_red_aurora.py) were
# supplied by the course instructor. The implementations below are mine.
# Run from the repository root.
# =============================================================

from pathlib import Path
import sys

import pandas as pd


base_dir = Path("Datos_Practicas")
if not base_dir.is_dir():
    raise FileNotFoundError(
        f"Directory not found: {base_dir}. Run this script from the repository root."
    )
sys.path.insert(0, str(base_dir.resolve()))

from cargar_red_aurora import load_csv


aurora = load_csv(base_dir)
measurements = aurora["measurements"]
events = aurora["events"]
locations = aurora["locations"]

# Every measurement_id must be different from the others
assert measurements["measurement_id"].is_unique, "Duplicate measurement_id found"
# Every location_id in measurements must also exist in locations
assert measurements["location_id"].isin(locations["location_id"]).all(), \
    "measurements contains a location_id that is not in locations"


# =============================================================
# WEEK 1 -- Represent
# =============================================================

## Exercise 1 -- Load the Data
# Write load_measurements(path) that reads measurements.csv into a
# DataFrame and returns it.
def load_measurements(path):
    path = Path(path)
    if not path.is_file():
        raise FileNotFoundError(f"File not found: {path}")
    return pd.read_csv(path)  # reads the CSV into a DataFrame


measurements = load_measurements(base_dir / "measurements.csv")

print(measurements.shape[0])  # number of rows
print(measurements.shape[1])  # number of columns


## Exercise 2 -- Name the Parts
# Identify record, field, key, variable, unit, and missing value in
# measurements.csv.
print(measurements)
# The indexer .loc finds rows/columns by label (ex: measurements.loc[10, 'value'])
# The indexer .iloc finds them by position (ex: measurements.iloc[10, 4])
# The equivalent of measurements$variable in R is measurements['variable']
record = measurements.loc[4]  # one row (a Series)
print(record)
field = measurements["value"]  # any single column (here: value)
print(field)
key = measurements["measurement_id"]  # the column that identifies each record
print(key)
variable = measurements["variable"]  # what is measured
print(variable)
unit = measurements["unit"]  # unit of the measured value
print(unit)
missing_value = measurements["quality"] == "missing"  # True where quality is "missing"
print(missing_value)


## Exercise 3 -- Three Representations
# Represent the first reading (M001) as a vector/list, as a data.frame
# row, and as an element of a collection.
r1 = measurements.loc[0]  # the chosen reading
print(r1)  # as a DataFrame row (a Series)
list_r1 = r1.to_list()  # as a list
print(list_r1)
vector_r1 = r1.to_numpy()  # as a vector (NumPy array)
print(vector_r1)
print(type(vector_r1))


## Exercise 4 -- Three Questions
# One question answered by position, one by identifier and one by time order.

# By position: what is the value of the first reading registered?
first_registration = measurements.loc[0, "value"]
print(first_registration)

# By identifier: what is the value of measurement M010?
measurement_byid = measurements.loc[measurements["measurement_id"] == "M010", "value"]
print(measurement_byid)

# By identifier (several): values measured at L07 or L10
measurements_byid2 = measurements.loc[measurements["location_id"].isin(["L07", "L10"]), "value"]
print(measurements_byid2)