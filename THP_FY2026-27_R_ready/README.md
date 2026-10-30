# THP FY2026-27 Data Aggregation — R-ready CSVs

Same rules as the FY2025-26 batch: original layout kept (Metric | Jul-26 … Jun-27 | TOTALS),
blanks -> NA, $ and commas stripped, title/spacer rows dropped, sheets split at their section
titles (SHW) or at the blank separator rows (client services).

Folders: 01 SHW (combined, plus greensboro/ and high_point/ — new this year) · 02 Higher Ground ·
03–05 Client Services (GSO / HP / HP+GSO) · 07 Treatment & Wellness · 08 Advocacy & Education
(07–08 are new sheets and empty so far). 06 is left free for the dashboard export.

Load/clean everything with clean_fy2026_27.qmd. Source-data issues are in data_issues.txt;
nothing was "fixed" — values match the workbook.
