# SA-C-DRO (v4.1.10)

**Conformal Prediction and Distributionally Robust Spatial Optimization for AI-Driven Healthcare Resource Allocation in the United States**

Author: Peter Sarpong ([ORCID](https://orcid.org/0009-0000-0871-8285)).

## Research artifact

This repository contains 15 downstream R implementations, 15 aggregate analytical tables, two aggregate evidence registers and a standalone Python headline checker. The manuscripts, figures, ZCTA-level case-study table T09, raw federal data and private provenance and audit materials are excluded from this public repository.

## Verification

Run `python verify_headlines.py` (Python 3.8 or later; standard library only). It recalculates 18 headline checks from frozen aggregate results, not raw data. Run `sha256sum -c SHA256SUMS.txt` before executing the checker to verify repository file bytes. The checker rewrites `verification_results.csv` deterministically.

## Original code and limitations

The R scripts preserve the historical GADCO identifiers and Windows directory conventions using USERPROFILE. They are reference implementations, not a portable end-to-end pipeline; missing Parquet files, fitted models and original project dependencies are required. Some scripts overwrite local outputs. Do not run them against a live project without backups. The available verification is frozen-artifact numerical verification, not independently established end-to-end replication.

Reported utilization is not unmet healthcare need. Allocation units are hypothetical. Geographic containment is empirical; partial-identification bounds are not confidence intervals. The historical comparison is exploratory and retrospective.

## Federal data sources

- HRSA UDS H80 and LAL 2024/2025: https://data.hrsa.gov/topics/health-centers/uds
- ACS 2020–2024 five-year estimates: https://www.census.gov/data/developers/data-sets/acs-5year/2024.html
- TIGER/Line 2024 geography: https://www.census.gov/geographies/mapping-files/time-series/geo/tiger-line-file.html

## License and citation

The MIT License applies to the author's original software and associated software documentation. Third-party data and derived materials remain subject to applicable source-specific terms; the MIT License does not supersede those terms. See `LICENSE` and `CITATION.cff`. Automated screening is limited to selected path, email and credential patterns and is not a privacy or legal certification.

Version v4.1.10 identifies this research artifact; no earlier version history is asserted. The [v4.1.10 tagged release](https://github.com/petersarpong1157-cmyk/sa-c-dro-healthcare-allocation/releases/tag/v4.1.10) was archived on Zenodo on 2 December 2026: [DOI 10.5281/zenodo.24751631](https://doi.org/10.5281/zenodo.24751631). Cite the archived version for reproducible results. Subsequent citation-only updates on main do not alter the tagged archive.
