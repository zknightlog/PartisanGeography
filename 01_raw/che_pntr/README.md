# che_pntr

Source: Che, Yi, Yi Lu, Justin Pierce, Peter Schott, and Zhigang Tao. 2022. "Did Trade Liberalization with China Influence U.S. Elections?" Journal of International Economics 139: 103652. Replication directory linked from readme.txt (Dropbox, replication_clpsz_jie).
File(s): input/ (raw data), programs/ (Stata .do files), interim/ (empty output folders), readme.txt, DCdensity.ado
Downloaded on: December 1, 2026 (file dates)

STATUS: NOT USED. The PNTR robustness check was dropped (decision 20).
Why: the replication package ships raw inputs and Stata code only. There is no ready-made county PNTR exposure file; the measure is built by clpsz_datacreate_replication.do (about 84 KB of Stata) from large tariff, import and County Business Patterns files. Running it needs Stata, which is paid software not available for this project, and porting the build to R is out of scope for a robustness check.
What remains: Che et al. is still cited in the literature review as evidence that the sign of the trade-exposure relationship changed over time, which motivates testing 2008 and 2010 as alternative break years. It is no longer used as a second exposure measure. The write-up states this as a limitation.
The files are kept for the record and in case Stata access becomes available.
