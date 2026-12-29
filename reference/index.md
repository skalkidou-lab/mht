# Package index

## MHT exposure entry points

One function per study definition. Each takes a person-week skeleton and
a table of dispensed prescriptions, and writes the derived exposure
columns onto the skeleton BY REFERENCE. They differ in the LMED
identifier column they read, in how the product categories are flagged,
and in whether the `rd_approach*` exposure variables are produced.

- [`add_lmed_v20261218()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261218.md)
  : Add 2026-12-18 MHT exposure, with and without PRE2DUP, to a skeleton
- [`add_lmed_v20261207()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261207.md)
  : Add 2026-12-07 MHT exposure, with and without PRE2DUP, to a skeleton
- [`add_lmed_v20261206()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261206.md)
  : Add 2026-12-06 MHT exposure, with and without PRE2DUP, to a skeleton
- [`add_lmed_v20261113()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261113.md)
  : Add 2026-11-13 MHT exposure to a person-week skeleton
- [`add_lmed_v20261112()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261112.md)
  : Add 2026-11-12 MHT exposure to a person-week skeleton
- [`add_lmed_v20261105()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261105.md)
  : Add 2026-11-05 MHT exposure to a person-week skeleton
- [`add_lmed_v20261002()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20261002.md)
  : Add 2026-10-02 MHT exposure to a person-week skeleton
- [`add_lmed_v20260924()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20260924.md)
  : Add 2026-09-24 MHT exposure to a person-week skeleton
- [`add_lmed_v20260922()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20260922.md)
  : Add 2026-09-22 MHT exposure to a person-week skeleton
- [`add_lmed_v20260902()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20260902.md)
  : Add 2026-09-02 MHT exposure to a person-week skeleton
- [`add_lmed_v20260828()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20260828.md)
  : Add 2026-08-28 MHT exposure variables to a person-week skeleton
- [`add_lmed_v20250909()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20250909.md)
  : Add 2026 MHT exposure variables to a person-week skeleton
- [`add_lmed_v20230509()`](https://skalkidou-lab.github.io/mht/reference/add_lmed_v20230509.md)
  : Add 2023 MHT exposure variables to a person-week skeleton

## Category tables

A table of the categories of an entry point, with their products and the
level each gives under each approach.

- [`describe_lmed_v20261218()`](https://skalkidou-lab.github.io/mht/reference/describe_lmed_v20261218.md)
  : Describe the PRE2DUP exposures of add_lmed_v20261218()
- [`lmed_category_table_v20261218()`](https://skalkidou-lab.github.io/mht/reference/lmed_category_table_v20261218.md)
  : The category table of add_lmed_v20261218()
- [`lmed_category_table_v20261207()`](https://skalkidou-lab.github.io/mht/reference/lmed_category_table_v20261207.md)
  : The category table of add_lmed_v20261207()

## Duration evidence

Evidence about the durations that LMED records for MHT dispensings, and
a comparison of the weeks without and with PRE2DUP, with small cells
suppressed.

- [`pre2dup_comparison_v20261207()`](https://skalkidou-lab.github.io/mht/reference/pre2dup_comparison_v20261207.md)
  : Compare MHT category weeks and approaches without and with PRE2DUP,
  2026-12-07
- [`pre2dup_comparison_v20261206()`](https://skalkidou-lab.github.io/mht/reference/pre2dup_comparison_v20261206.md)
  : Compare MHT category weeks and approaches without and with PRE2DUP
- [`pre2dup_evidence_v20261204()`](https://skalkidou-lab.github.io/mht/reference/pre2dup_evidence_v20261204.md)
  : Evidence on LMED durations for MHT, without PRE2DUP, 2026-12-04

## Synthetic fixtures

Small synthetic tables carrying no real person data, used by the
examples and by the test suite. The prescription tables differ only in
the name of the person identifier column.

- [`fake_lmed_2026`](https://skalkidou-lab.github.io/mht/reference/fake_lmed_2026.md)
  : Synthetic LMED prescriptions in the 2026 column layout
- [`fake_lmed_2023`](https://skalkidou-lab.github.io/mht/reference/fake_lmed_2023.md)
  : Synthetic LMED prescriptions in the 2023 column layout
- [`fake_skeleton_mht`](https://skalkidou-lab.github.io/mht/reference/fake_skeleton_mht.md)
  : Synthetic person-week skeleton
