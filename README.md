# Red Aurora — Data Structures and Algorithms

An undergraduate programming project applying data structures and algorithms to the Red Aurora dataset, with implementations in Python and R.

## Contents

- `practice_block_1.py` and `practice_block_1.R` — organising and querying data.
- `practice_block_2.R` — binary search trees, priority queues and graph traversal/shortest-path algorithms.
- `practice_block_3.R` — file formats, SQLite, greedy algorithms, merge sort and dynamic programming.
- `Datos_Practicas/` — the CSV files, SQLite database, metadata, schema and course-provided data loaders.

The exercise structure and data loaders were supplied as part of the course. The implementations identified as mine in the scripts were completed by me. In Block 3, functions explicitly marked as given are course-provided.

## Requirements

### Python

- Python 3.10 or later
- `pandas`

Install the dependency with:

```bash
python -m pip install pandas
```

Run the Python implementation from the repository root:

```bash
python practice_block_1.py
```

### R

Block 1 uses base R. Blocks 2 and 3 require additional packages:

- Block 2: `igraph`, `collections`
- Block 3: `readr`, `DBI`, `RSQLite`, `terra`

Install any missing packages from the R console with `install.packages("package_name")`.

Run each R script with the repository root as the working directory, for example:

```r
source("practice_block_1.R")
```

## Dataset

The scripts expect the `Datos_Practicas` directory to remain in the repository root. The loaders and scripts use the supplied filenames and column names.

The optional elevation-raster exercise in Block 3 looks for `madrid_dem.tif` inside `Datos_Practicas`. That file is not included; the script handles its absence.

## Notes

This repository documents selected coursework and my implementations. It is not presented as a production-ready software package. The dataset is included with the course instructor's permission for publication in this repository.
