# Association Rule Mining Algorithms for Market Basket Analysis

This R Shiny research project discovers co-purchase patterns in Online Retail II, compares five exact frequent itemset algorithms under matched conditions, and measures whether frozen discovery rules persist in a later period. It uses StockCode as the product identifier and the invoice as the basket. Retail outputs include cross-sell candidates, bundles, related product placement and inventory coordination evidence.

The [measured research summary](results/reports/research-summary.md) records the completed 60-run pilot and full temporal evaluation. The 240-run default grid is available for additional experiments.

## Start on Windows

Install 64-bit R and the version of Rtools listed for your R release. The project was developed with R 4.6.1, Rtools 4.5 and fim4r 1.8. R 4.5 or newer is required by this project. Use R 4.6.1 for the closest match to the supplied lockfile. [R for Windows](https://cran.r-project.org/bin/windows/base/) · [Rtools](https://cran.r-project.org/bin/windows/Rtools/)

Open PowerShell in the project folder. If `Rscript` is on PATH, run the following.

```powershell
Rscript scripts/install_packages.R
Rscript scripts/download_dataset.R
Rscript scripts/prepare_dataset.R
Rscript -e "shiny::runApp('.', launch.browser=TRUE, host='127.0.0.1')"
```

If PowerShell cannot find R, set `RSCRIPT_EXE` to your installation and invoke it explicitly. The path below is an example for the version used to develop the project.

```powershell
$env:RSCRIPT_EXE = 'C:\Program Files\R\R-4.6.1\bin\Rscript.exe'
& $env:RSCRIPT_EXE scripts/install_packages.R
& $env:RSCRIPT_EXE scripts/prepare_dataset.R
.\start_app.bat
```

`start_app.bat` searches `RSCRIPT_EXE`, `R_HOME`, PATH, and installations under Program Files. It verifies dependencies before starting Shiny and opens the app at a local loopback address.

**VS Code.** Open the project folder and use the same PowerShell commands in the integrated terminal.

**RStudio.** Set the working directory to the project folder. Run the following in the R console, or open `app.R` and choose **Run App** after setup.

```r
source("scripts/install_packages.R")
source("scripts/prepare_dataset.R")
shiny::runApp(".", launch.browser = TRUE, host = "127.0.0.1")
```

### Dependencies and reproducibility

The installer places packages under `.runtime/library`. It installs CRAN dependencies and then builds `fim4r` from an upstream source archive. Windows requires Rtools for that build. The installer checks the five native entry points and prints missing dependencies on failure.

```powershell
Rscript scripts/restore_environment.R
```

Use `restore_environment.R` for the versions recorded in `renv.lock`. If the default CRAN mirror is slow or inaccessible, set `MBA_CRAN` and retry installation. If automatic fim4r download fails, download its source archive from the author or the arules-maintained mirror, then set `MBA_FIM4R_SOURCE` to the local archive. [Borgelt's fim4r distribution](https://borgelt.net/fim4r.html) · [arules fim4r interface and installation](https://michael.hahsler.net/arules/reference/fim4r.html)

Run `Rscript scripts/snapshot_environment.R` after intentionally changing dependencies to update the lockfile from the installed versions.

```powershell
$env:MBA_CRAN = 'https://cran.r-project.org'
$env:MBA_FIM4R_SOURCE = 'C:\Downloads\fim4r_1.8.tar.gz'
Rscript scripts/install_packages.R
```

For an Rtools build error, check the Rtools version, close R sessions using the project packages, and run `R CMD config CC` from a terminal where R and Rtools are available. Set `RTOOLS45_HOME` if Rtools 4.5 was installed outside its standard directory. Use the compiler and incomplete-package messages from the install output to diagnose the failure.

### Dataset download and manual loading

Daqing Chen's **Online Retail II** contains 1,067,371 invoice lines for a UK giftware retailer from December 2009 to December 2011. It includes wholesale customers and missing customer identifiers. UCI distributes the workbook under CC BY 4.0. [Dataset page and license](https://archive.ics.uci.edu/dataset/502/online+retail+ii) · [Dataset DOI](https://doi.org/10.24432/C5CG6D)

The automatic loader uses the official UCI ZIP and can retry with the official direct XLSX endpoint. For manual loading, extract the workbook as `data/raw/online_retail_II.xlsx`, upload it in Dataset Explorer, or pass its path to the preparation script.

```powershell
Rscript scripts/prepare_dataset.R 'C:\Downloads\online_retail_II.xlsx'
```

Preparation writes a source hash, raw and selected date ranges, a line-by-line cleaning reconciliation and the excluded StockCode inventory to `data/processed/`. The raw workbook and generated data caches are ignored by Git.

## Free deployment on an Oracle Cloud VM

The full app runs in Docker with WebSocket support and a persistent volume for new experiments. Oracle Always Free includes the Ampere A1 Flex shape within the free quota in your home region, subject to available capacity. Oracle can reclaim idle free instances. [Always Free resources](https://docs.oracle.com/en-us/iaas/Content/FreeTier/freetier_topic-Always_Free_Resources.htm)

### Create the VM

1. Create an [Oracle Cloud Free Tier account](https://www.oracle.com/cloud/free/) and sign in. Oracle may ask for payment card verification during signup. Keep the tenancy on Free Tier. [Free Tier documentation](https://docs.oracle.com/en-us/iaas/Content/FreeTier/freetier.htm)
2. In the Oracle console, create a compute instance. Choose an Always Free eligible Ubuntu ARM image and `VM.Standard.A1.Flex`. Use up to **2 OCPUs and 12 GB RAM total** within your free quota. Assign a public IPv4 address and use an SSH public key you control. [Creating an instance](https://docs.oracle.com/en-us/iaas/Content/Compute/Tasks/launchinginstance.htm)
3. Keep SSH ingress limited to your IP. Allow inbound TCP 80 and 443 in the cloud network rules and any host firewall. These ports serve HTTPS and certificate validation. The app's port 10000 stays inside Docker.

### Upload and start BasketIQ

Use the prepared Docker ZIP. It includes the Online Retail II workbook, matching prepared data, three benchmark jobs, one hold-out job, and the locked source archive for fim4r. To create a new copy from this project with the current results, run `Rscript --vanilla deploy/bundle.R .runtime/basketiq-docker` from the working project and zip that new folder's contents.

Upload the ZIP to your Ubuntu VM using SCP. In PowerShell, replace `YOUR_VM_IP` with the actual public IPv4 address.

```powershell
scp .runtime/basketiq-docker.zip ubuntu@YOUR_VM_IP:~/
ssh ubuntu@YOUR_VM_IP
```

On the VM, install Docker and extract the bundle.

```bash
sudo apt-get update
sudo apt-get install -y docker.io docker-compose-v2 unzip
sudo systemctl enable --now docker
mkdir -p ~/basketiq
unzip ~/basketiq-docker.zip -d ~/basketiq
cd ~/basketiq
sudo docker run --rm -it caddy:2.11-alpine caddy hash-password
cp .env.example .env
chmod 600 .env
```

Set `BASKETIQ_HOST` in `.env` to the public IPv4 address or an existing DNS name pointing to it, without a scheme or port. Set `BASKETIQ_PASSWORD_HASH` to the printed hash and keep it inside single quotes so Docker Compose preserves dollar signs. Share the username and original password privately with your evaluators. Caddy handles HTTPS and WebSocket forwarding. [Caddy authentication](https://caddyserver.com/docs/caddyfile/directives/basic_auth) · [Let's Encrypt IP certificates](https://letsencrypt.org/2026/03/11/shorter-certs-certbot)

```bash
sudo docker compose up -d --build
sudo docker compose ps
sudo docker compose logs --tail=100 proxy
```

Open `https://YOUR_VM_IP/`, or the configured hostname, and confirm the application loads. Overview should show **39,734 baskets** and Hold-out Validation should show **758 of 883 stable rules**. Run a small five-way grid in Development mode to verify that the VM can mine and save new results.

The app volume holds uploads, prepared data, job history, and presets across restarts. Caddy uses a separate volume for its certificate state. Keep the VM, its address, and these volumes for the duration of the submission. The saved results retain their original hardware metadata. New runs record the VM's environment.

### Local container check

Run these from the extracted bundle with Docker available.

```powershell
docker build -t basketiq .
docker run --rm -p 127.0.0.1:10000:10000 -v basketiq-state:/var/lib/basketiq basketiq
```

Open [http://127.0.0.1:10000](http://127.0.0.1:10000). Building the source checkout without a seed starts the app with an empty dataset. Use **Dataset Explorer → Prepare dataset** to download the workbook.


## BasketIQ workspace

BasketIQ is the Shiny interface for this research project. Use the workspace, measured job, and verified configuration selectors above the main content to control which saved results the analytical pages use. The app opens the latest matching research job when one is available.

| Area | Pages |
| --- | --- |
| Workspace | Overview and Dataset Explorer |
| Retail Intelligence | Market Basket Analysis, Association Rules, Product Recommendations, Product Bundles, and Business Insights |
| Research Lab | Mining Lab, Algorithm Comparison, Scalability Analysis, Itemset Verification, and Hold-out Validation |
| System | Experiment History, Export Reports, Settings, and Methodology |

Use the header to collapse the sidebar, find a page with Ctrl+K, switch themes, or open exports. The browser stores theme and sidebar preferences. The product name, tagline, and logo path are configured in `config/branding.R`.

Market Basket Analysis filters the active verified result. Selecting a date range recounts the saved candidate itemsets and rules on matching archived baskets. Discovery of additional itemsets requires a mining run. Dataset Explorer sends table pages to the browser on demand. The full raw table loads on request when the matching workbook is available locally.

Mining Lab saves named configurations under `.runtime/presets`. Experiment History uses labels alongside the measured jobs and moves a confirmed deletion into the corresponding `.trash` directory under the local results workspace. Reopening an archived result depends on its original dataset and supporting cache files. Related file paths from earlier jobs can still refer to the original project directory.

Export Reports supports configurable HTML reports, the full Markdown research summary, CSV tables, and PNG figures. SVG chart export uses Cairo when available. Excel export appears when the optional `writexl` package is installed.


## Architecture and KDD workflow

| Stage | Implementation |
| --- | --- |
| Selection | `data_loader.R` reads both sheets and normalizes column aliases. Header types preserve identifiers and parse Excel dates. Entire valid invoices are selected in a fixed seeded order. The 25%, 50%, 75% and 100% subsets use nested prefixes of that order. |
| Preprocessing | `preprocessing.R` audits the date split, applies ordered cleaning rules and deduplicates invoice–StockCode pairs. It retains rows with missing Customer ID and resolves label variation using the most frequent normalized description and a deterministic tie-break. |
| Transformation | `transformation.R` creates binary sparse `arules` transactions and a consistent per-grid item universe. The project hashes the workbook, cleaning policy, invoice IDs and sparse conversion code for cache reuse. |
| Data mining | `mining_engine.R`, `memory_monitor.R` and `benchmarking.R` run isolated fim4r workers and compare canonical sorted itemsets and absolute supports against Apriori. |
| Interpretation and evaluation | `rule_analysis.R` builds rules from fully validated itemsets, evaluates frozen rules in the hold-out period, and generates evidence-based recommendations. `presentation.R` builds comparison views, charts and research summaries. |

### Data cleaning and temporal split

Both raw sheets are read. `Year 2009-2010` runs from December 1, 2009 to December 9, 2010, and `Year 2010-2011` starts December 1, 2010. The fixed boundary is **December 1, 2010 at 00:00** in workbook clock time. Discovery uses earlier timestamps from the first sheet. Hold-out uses timestamps on or after the boundary from the second sheet. The first sheet loses 22,523 rows from the overlapping interval. Date values retain their workbook wall-clock meaning and are represented as UTC without a time-zone shift. An invoice remaining in both periods fails preparation. The pooled experiment uses the two exclusive windows, so duplicate overlap cannot increase its support counts.

Cleaning attributes each removal to the first applicable stage in `config/settings.R`. It removes missing timestamps and out-of-window lines, cancellations by prefix, nonpositive or nonfinite quantities, invalid IDs, non-merchandise, missing descriptions and duplicate basket entries. The source code inspection distinguished postage (`POST`, `DOT`), carriage (`C2`), discounts (`D`), samples (`S`), manual items or adjustments (`M`, `B`, `ADJUST`), bank or marketplace charges and gift vouchers. Observed `DCGS` product codes and the `PADS` merchandise code are retained alongside five-digit merchandise codes with optional suffixes. A configurable denylist, product format and administrative-description filter govern exclusions. Review the emitted excluded-code inventory when changing policy. Product descriptions are presentation labels. Similar descriptions do not merge distinct StockCodes.

### Sparse encoding and support

The minimum support is a proportion. On `N` invoices, the minimum joint count is `ceiling(support × N)` with a floating-point tolerance at integral boundaries. All five native wrappers receive that count through `supp = -count`, `target = "frequent"`, the same `zmin` and `zmax`, and `report = "a"` for absolute counts. The project uses the `arules` integer transaction representation with the verified direct fim4r entry points. This avoids relative-threshold rounding and conversion of fractions back to counts.

The rare-count setting defaults to `1`. Its effective value is capped at the smallest support count tested anywhere in the grid. Items are filtered once using counts from the largest selected nested sample, so a discarded item cannot meet support in any smaller sample. Empty baskets keep their invoice rows. A reserved item ID appears only in empty baskets on the native interface and is excluded from canonical itemsets. Hold-out constructs the candidate item universe from training alone and includes all valid hold-out invoices in the denominator.

## Reproduce the research

```powershell
# Bounded smoke experiment on 1,200 actual invoices
Rscript scripts/run_benchmarks.R config/smoke_config.yml

# Reproduce the bounded pilot on 25% and 100% of valid invoices
Rscript scripts/run_benchmarks.R config/pilot_config.yml

# Optional full experimental grid after reviewing configured limits
Rscript scripts/run_benchmarks.R config/benchmark_config.yml

# Full training-period discovery and second-period evaluation
Rscript scripts/run_holdout_validation.R config/holdout_config.yml

# Write a Markdown research report using the latest stored research jobs
Rscript scripts/generate_report.R
```

The default benchmark grid uses all five algorithms, four invoice fractions, four support levels (5%, 2%, 1%, 0.5%) and three repetitions, for 240 planned runs. Adjust the YAML or select a smaller grid in the Mining Lab. Use `--development` to select a capped sample from the real data and `--force` to run again when matching results exist. The CLI accepts a custom YAML path. The default bounds are itemset lengths 1–3, one isolated mining worker at a time, and 60 seconds of mining per method. A memory limit is optional. Expensive work starts only on command or button press.

Wall-clock timing covers the common `arules` list conversion, empty basket encoding and native fim4r call, including construction of the native return value. It excludes process startup, dataset I/O, cleaning, final canonicalization, correctness checks, rule induction, result serialization and visualization. Execution order is randomized with a fixed seed. A speedup pairs same-fraction, same-support and same-repetition successful runs and divides Apriori's elapsed time by the candidate's elapsed time. Zero-duration and failed measurements produce no speedup. Runtime aggregates use successful runs and show how many runs were planned and attempted.

Peak memory is the operating system's process resident-memory high-water mark in the mining interval, including native allocations. On Windows, the worker records baseline working set and the process lifetime peak. The mining interval gets an exact peak if it established a new high-water mark, or if the initial working set was already at the process peak. Linux attempts to reset its resident high-water mark at the interval boundary. Other cases show mining peak as unavailable. Sampled RSS and lifetime peak are stored separately. A configurable RSS polling guard is best effort and checks observed lifetime peaks when available. Worker timeouts, cancellations and failures remain in the run table.

### Correctness, rules and validation

Open **Algorithm comparison → Correctness** for missing or additional itemsets, count mismatches and repetition-level outcomes. A configuration unlocks shared rules only if all five methods complete and match, and Apriori stays consistent across repetitions. The project sorts identifiers inside each set and checks exact integer counts. Any differences are saved as a separate diagnostic table.

The shared result generates rules once per verified configuration. Nonempty antecedents and consequents are represented as `arules` rules. A rule's support is `P(A∪B)`, confidence is `P(A∪B)/P(A)`, lift is `confidence/P(B)`, leverage is `P(A∪B) − P(A)P(B)`, and conviction is `(1−P(B))/(1−confidence)`. Joint count is the number of baskets containing every item in the rule. Confidence 1 can produce infinite conviction. `0/0` is undefined. The Rule Explorer supports threshold, length, product, ranking, consequent and redundancy filters.

Hold-out discovery mines only the earlier period. Its default filters keep rules at least 30% confident and with lift above 1, using a 1% mining support. The frozen rules are tested against the entire later period. Default stability requires both sides to occur, hold-out support of at least 0.5%, confidence of at least 30%, and lift above 1. Absent sides are reported separately and remain in the stability-rate denominator. The rules, criteria, original and reevaluated metrics are stored in the hold-out job directory.

### Recommendations and export

Select a verified job configuration in the sidebar, then open Product Recommendations and search by description or StockCode. Single-product mode requires an exact one-product antecedent. Basket mode permits matching complete antecedents contained in the basket, excludes products already selected, and deduplicates consequent items. Tables display the supporting rule and observed confidence. Business Insights ranks measured candidate bundles and algorithm options from available evidence.

Use the page-level CSV buttons for measured runs, summary statistics, correctness, itemsets, rules, hold-out outcomes and product recommendations. Chart cards export PNG, and Overview exports a Markdown research report. All individual mining runs and their itemsets are persisted under `results/benchmarks/<workspace>/<job>/`. Relevant files include `runs.csv`, `summary.csv`, `correctness.csv`, `metadata.json`, `result.rds`, worker logs, itemset RDS files and rule CSVs. Hold-out jobs have a separate directory. Development and research workspaces have independent result histories.

## Tests and troubleshooting

```powershell
Rscript scripts/run_tests.R
Rscript scripts/smoke_app.R
```

The fixtures are synthetic tests with hand-computable answers. The tests check every native miner, exact support, empty baskets, cleaning reconciliation, sampling, metrics, temporal validation, recommendation matching and worker timeouts. The real-workbook test verifies the official row counts, date type and source fingerprint when the workbook is present. The Shiny smoke test starts a local server and verifies the HTTP response, all sixteen workspace pages, the design stylesheet, and the navigation script. The separate data smoke configuration exercises actual UCI baskets from preparation through rules and exports.

| Symptom | Check |
| --- | --- |
| `Rscript` is missing | Use `RSCRIPT_EXE`, add the R `bin` folder to PATH, or launch from an RStudio project working directory. |
| A CRAN package is unavailable | Check your R version, retry another mirror or restore the lockfile. |
| `fim4r` cannot load | Check matching Rtools, reinstall from the documented source archive and inspect `scripts/install_packages.R` output. Algorithms require this package. |
| Workbook download failed | Open the UCI dataset page, extract its XLSX, and run manual preparation. |
| No itemsets or rules | Check the successful run, selected verified configuration, minimum support and rule filters. A job with incomplete correctness records has no shared rules. |
| Mining peak is unavailable | View baseline, sampled RSS, and lifetime peak separately in the individual run table. The mining peak column requires an attributable OS high-water mark. |
| Worker limits are exceeded | Inspect its status and log. Run a separately labeled, smaller or higher-support configuration if needed. |

## Research limitations

This is an observational analysis of one retailer. Giftware seasonality, assortment changes, repeat or wholesale orders, code quality and very sparse relationships can affect results. A confidence value describes the observed matching baskets. Bundles and placements should be evaluated in retail experiments. Inventory suggestions use joint demand as evidence for coordination. The project has no demand forecasting model. Runtime and memory results depend on the laptop, R and package versions, competing processes, itemset bounds, support, and the number of repetitions.

## Project layout

```text
app.R, global.R, start_app.bat    Shiny entry points
config/                          Cleaning, default grid, smoke, and hold-out settings
R/                               Data, mining, evaluation, rule, and reporting functions
modules/                         BasketIQ shell, shared components, and workspace modules
scripts/                         Setup, preparation, CLI experiments, tests, and report
tests/testthat/                  Unit and integration tests
data/{raw,processed,transactions}/
results/{benchmarks,holdout,charts,reports}/
www/                             Dashboard styles, navigation script, and SVG brand mark
renv.lock                        Recorded R dependencies
```

## References

- Agrawal, R., & Srikant, R. (1994). Fast algorithms for mining association rules. *Proceedings of the 20th International Conference on Very Large Data Bases*, 487–499. [VLDB paper](https://www.vldb.org/conf/1994/P487.PDF)
- Han, J., Pei, J., & Yin, Y. (2000). Mining frequent patterns without candidate generation. *Proceedings of ACM SIGMOD 2000*, 1–12. [ACM DOI](https://doi.org/10.1145/342009.335372)
- Chen, D. (2012). *Online Retail II* [Dataset]. UCI Machine Learning Repository. [Dataset DOI](https://doi.org/10.24432/C5CG6D)
- Borgelt, C. (2012). Frequent item set mining. *WIREs Data Mining and Knowledge Discovery, 2*(6), 437–456. [DOI](https://doi.org/10.1002/widm.1074) · [fim4r implementation](https://borgelt.net/fim4r.html)
- Package documentation. [arules](https://michael.hahsler.net/arules/) · [arulesViz](https://michael.hahsler.net/arulesViz/) · [Shiny](https://shiny.posit.co/r/reference/shiny/latest/) · [bslib](https://rstudio.github.io/bslib/) · [callr](https://callr.r-lib.org/) · [ps memory counters](https://ps.r-lib.org/reference/ps_memory_info.html) · [renv](https://rstudio.github.io/renv/)
