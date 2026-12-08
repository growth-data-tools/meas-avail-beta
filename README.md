# Growth Data Availability Explorer (co-author test version)

**Purpose:** Test version of the Growth Data Availability Explorer, shared with co-authors for feedback before public release.

**Use the app:** https://growth-data-tools.github.io/meas-avail-beta/

The app shows how many visits and patients in a pediatric growth dataset have weight, height, and head circumference available, with filters and stratifiers. It runs entirely in your web browser (via [Shinylive](https://posit-dev.github.io/r-shinylive/)); nothing is installed, and uploaded files are not sent to any server. The first load can take up to a minute.

**Do not upload real patient data.** Use the "Load demo data" button (a synthetic dataset of 1,000 children) or other synthetic data.

This repository is temporary and will be closed after the public release.

## Contents

- `app/`: the app source (`app.R`) and the synthetic demo data.
- `docs/`: the built Shinylive site served by GitHub Pages.

License: MIT (see `LICENSE`).
