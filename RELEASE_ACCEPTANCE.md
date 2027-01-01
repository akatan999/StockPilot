# StockPilot release acceptance

## v1.0.1 production example

The owner accepted the four scientific validation cases. The public payload contains CBH, Pandalus and ICCAT Yellowfin. The definitive CBH release example includes five valid retrospective peels and eight 1,000-draw scenarios with native MSY references, a 75,236-tonne 2025 bridge and 2026–2027 F-controlled years. Its management scenario at nominal zero uses absolute native apical F = 0.001. The production gate validates availability, pairing and defaults from the compressed example. Yellowfin’s saved assessment has no newly generated stochastic forecasts. DPS remains an independent internal case.

## v1.0 release acceptance

**Prof. Massimiliano Cardinale**

## Accepted implementation

The owner accepted the fresh Pandalus assessment, five retrospective peels, fitted diagnostics and complete corrected forecast workflow in Windows RStudio. The definitive forecast used eight scenarios with 1,000 draws each, the 4,557-tonne fixed-catch bridge in 2025, and F-controlled years 2026–2027. The nominal zero scenario used absolute apical F = 0.001.

| Independent owner check | Result |
| --- | --- |
| Frozen release integrity | All 225 accepted candidate files matched their SHA-256 manifest. The same payload was checked in the release tree and the isolated copy. The v1.0 manifest records the subsequent documentation-only finalisation. |
| Empty-library installation | Passed under Windows and R 4.5.0. All 25 listed dependencies resolved, 23 from the isolated library and two from standard R. Quarto 1.10.19 and PowerShell resolved. |
| Full presentation and reports | Passed. Full recorded 136 present, four legitimate skips and zero failures. The verified Pandalus map was first in Data. The HTML and Word technical reports were generated. |
| Numerical reproduction | Passed. Eight scenarios, 8,000 saved paths, 24,000 forecast draw-years, 4,557-tonne bridge, 24 accepted annual F checks, and byte-identical displayed Kobe quadrant tables. |
| No scientific execution | Execution records confirm assessment estimation, retrospective execution and new forecasts were skipped. |
| Visual acceptance | Completed by the owner for the independently regenerated Full modular presentation. |

The initial checksum gate compared an attributed R `hash` object with a plain character string. The hexadecimal strings were identical. The acceptance helper converted the hash to a plain character vector before the same exact check. The underlying SHA-256 digest and all 225 file checks were preserved.

Three R packages differed from the recorded development versions:

| Package | Development | Independent installation |
| --- | --- | --- |
| MASS | 7.3-66 | 7.3-65 |
| Matrix | 1.7-6 | 1.7-3 |
| rmarkdown | 2.32 | 2.33 |

The saved-output reproduction passed with these installed versions. No package substitution or numerical tolerance change was made to obtain the pass.

## Portability and scope

The candidate's master launcher discovers its installation root. The three portable bundles retain the accepted CBH R1 case, corrected Pandalus results, and verified YFT fit. Isolated checks also passed for Standard and Custom presentations. Both the installation guide and user manual are supplied as HTML and PDF. Examples require only the public R dependencies for saved-result rendering; an authorised local stock polygon is needed to reproduce a map, and original SS3 inputs and a compatible external executable are needed to reproduce a fit.

Earlier clean-location tests found two rendering issues, one in the Quarto CLI output-directory flag and one resolving a stock-map path. The candidate fixed those portability issues without changing scientific calculations. The historical regression fixture was not executed because it was unavailable. Other platforms were not independently tested. See [release notes](RELEASE_NOTES.md) for scientific limits and [rights and attribution](ASSET_RIGHTS.md) for the approved distribution scope.

The scientific implementation and numerical artifacts are frozen. The owner confirmed the necessary release rights. Commit, push, tagging and publication await explicit owner authorization.
