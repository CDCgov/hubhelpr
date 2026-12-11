# hubhelpr

<!-- badges: start -->
[![R-CMD-check](https://github.com/CDCgov/hubhelpr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/CDCgov/hubhelpr/actions/workflows/R-CMD-check.yaml)
[![codecov](https://codecov.io/gh/CDCgov/hubhelpr/graph/badge.svg?token=1O8OW6N0TT)](https://codecov.io/gh/CDCgov/hubhelpr)
<!-- badges: end -->

## Overview

`hubhelpr` is an in-progress R package for maintaining the CDC/CFA respiratory virus forecast hubs: [covid19-forecast-hub](https://github.com/CDCgov/covid19-forecast-hub) and [rsv-forecast-hub](https://github.com/CDCgov/rsv-forecast-hub).

It provides functions for:

- **Target Data**: pulling NHSN hospital admissions and NSSP emergency department visit data and writing hubverse-format time-series and oracle-output target data (see: `update_hub_target_data()`, `generate_oracle_output()`).
- **Forecast Generation**: producing the hubs' baseline and ensemble models (see: `generate_hub_baseline()`, `generate_hub_ensemble()`).
- **Visualization Data**: generating the weekly summary files and web text for the public visualizations at [CDC.gov](https://www.cdc.gov/cfa-modeling-and-forecasting/) (`write_ref_date_summary_*()`, `write_webtext()`).
- **Submission Management**: checking that pull requests concern only authorized model-output directories so they can be auto-approved (see: `check_changes_for_autoapproval()`).
- **Hub Utilities**: disease/hub name mappings and hub-config task helpers (see: `get_hub_name()`, `get_hub_tasks()`).

The full function reference can be found at <https://cdcgov.github.io/hubhelpr/>.

## Hub Connectivity

Three public repositories depend on: `hubhelpr`.

```mermaid
flowchart TB
    PKG["<b>R package</b><br/>generate_hub_baseline()<br/>generate_hub_ensemble()<br/>update_hub_target_data()<br/>write_webtext()"]
    ACT["<b>actions/</b><br/>7 composite actions"]

    COVID["<b>covid19-forecast-hub</b><br/>model-output/ target-data/"]
    RSV["<b>rsv-forecast-hub</b><br/>model-output/ target-data/"]
    REPORTS["<b>cfa-forecast-hub-reports</b><br/>weekly-summaries/ config/"]

    PKG -.->|"installed by setup-hubhelpr"| ACT

    ACT -->|"update-target-data, generate-baseline,<br/>generate-ensemble, check-authorized-users,<br/>s3-bucket-upload"| COVID
    ACT -->|"same five actions"| RSV
    ACT -->|"generate-viz-data"| REPORTS

    COVID ==>|"covid-ensemble-added"| REPORTS
    RSV ==>|"rsv-ensemble-added"| REPORTS

    REPORTS -.->|"config/&lt;hub&gt;/*.toml read back<br/>via hub_reports_path"| PKG
```

N.B.: base lines are workflow invocations, bold lines are `repository_dispatch` events, and dotted lines are code & configuration dependencies.

## GitHub Actions

Most hub maintenance runs through the composite actions in [`actions/`](actions/).

| Action | Purpose |
|---|---|
| `setup-hubhelpr` | set up R with `hubhelpr` installed (required to run first); `version` pins the version installed, defaulting to `main` |
| `update-target-data` | pull NHSN/NSSP data and open a PR with updated target data |
| `generate-baseline` | generate baseline forecasts and open a PR |
| `generate-ensemble` | generate ensemble forecasts and open a PR (errors instead if an ensemble for the reference date is already in the hub, unless `overwrite_existing: "true"`) |
| `check-authorized-users` | validate PR changes for auto-approval |
| `generate-viz-data` | generate weekly visualization data files and open a PR |
| `s3-bucket-upload` | upload hub contents to a hubverse-format AWS S3 bucket |

```yaml
- uses: cdcgov/hubhelpr/actions/setup-hubhelpr@main
  with:
    version: "*release" # latest release, can also pin a tag, branch, or a commit hash
- uses: cdcgov/hubhelpr/actions/generate-baseline@main
  with:
    disease: "covid" # 'covid' or 'rsv'
    reference_date: ${{ inputs.reference_date }}
    github_token: ${{ secrets.GITHUB_TOKEN }}
```

Used By

- [covid19-forecast-hub](https://github.com/CDCgov/covid19-forecast-hub) and [rsv-forecast-hub](https://github.com/CDCgov/rsv-forecast-hub): target-data, baseline, ensemble, and PR auto-approval workflows.
- [cfa-forecast-hub-reports](https://github.com/CDCgov/cfa-forecast-hub-report): weekly visualization data for the public CDC.gov forecast pages.
- cfa-forecast-hub-internal-reports (internal): hub/model naming helpers in evaluation reports.

## Getting Started

You can install `hubhelpr` via [`pak`](https://pak.r-lib.org/). If you do not yet have `pak`, you should be able to install it with `install.packages('pak')`.

Once `pak` is installed, run the following in an R session:

```R
pak::pkg_install('cdcgov/hubhelpr')
```

You can also install `hubhelpr` using the `remotes` R package (which itself can be installed with `install.packages('remotes')`):

``` r
remotes::install_github('cdcgov/hubhelpr')

```

## Project Admins

- Subekshya Bidari, zib2@cdc.gov (CDC/IOD/ORR/CFA)

## Disclaimers

### General Disclaimer

This repository was created for use by CDC programs to collaborate on public health related projects in support of the [CDC mission](https://www.cdc.gov/about/organization/mission.htm). GitHub is not hosted by the CDC, but is a third party website used by CDC and its partners to share information and collaborate on software. CDC use of GitHub does not imply an endorsement of any one particular service, product, or enterprise.

### Public Domain Standard Notice

This repository constitutes a work of the United States Government and is not
subject to domestic copyright protection under 17 USC § 105. This repository is in
the public domain within the United States, and copyright and related rights in
the work worldwide are waived through the [CC0 1.0 Universal public domain dedication](https://creativecommons.org/publicdomain/zero/1.0/).
All contributions to this repository will be released under the CC0 dedication. By
submitting a pull request you are agreeing to comply with this waiver of
copyright interest.

### License Standard Notice

This repository is licensed under ASL v2 or later.

This source code in this repository is free: you can redistribute it and/or modify it under
the terms of the Apache Software License version 2, or (at your option) any
later version.

This source code in this repository is distributed in the hope that it will be useful, but WITHOUT ANY
WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A
PARTICULAR PURPOSE. See the Apache Software License for more details.

You should have received a copy of the Apache Software License along with this
program. If not, see http://www.apache.org/licenses/LICENSE-2.0.html

The source code forked from other open source projects will inherit its license.

### Privacy Standard Notice

This repository contains only non-sensitive, publicly available data and
information. All material and community participation is covered by the
[Disclaimer](https://github.com/CDCgov/template/blob/master/DISCLAIMER.md)
and [Code of Conduct](https://github.com/CDCgov/template/blob/master/code-of-conduct.md).
For more information about CDC's privacy policy, please visit [http://www.cdc.gov/other/privacy.html](https://www.cdc.gov/other/privacy.html).

### Contributing Standard Notice

Anyone is encouraged to contribute to the repository by [forking](https://help.github.com/articles/fork-a-repo)
and submitting a pull request. (If you are new to GitHub, you might start with a
[basic tutorial](https://help.github.com/articles/set-up-git).) By contributing
to this project, you grant a world-wide, royalty-free, perpetual, irrevocable,
non-exclusive, transferable license to all users under the terms of the
[Apache Software License v2](http://www.apache.org/licenses/LICENSE-2.0.html) or
later.

All comments, messages, pull requests, and other submissions received through
CDC including this GitHub page may be subject to applicable federal law, including but not limited to the Federal Records Act, and may be archived. Learn more at [http://www.cdc.gov/other/privacy.html](http://www.cdc.gov/other/privacy.html).

### Records Management Standard Notice

This repository is not a source of government records but is a copy to increase
collaboration and collaborative potential. All government records will be
published through the [CDC web site](http://www.cdc.gov).
