# Engine checks for the SWMM 4.4H Lean findings (stages 23 to 28)

Small made-up decks and scripts behind findings 52 to 66 of *SWMM 4.4H in Lean: running findings*.
Each folder builds a stock engine and, where there is one, a patched copy, runs both, and writes
`results.txt`. The `results.txt` files here are from gfortran 13.3 on Linux.

## Setup

```sh
sh build_swmm44h.sh WCH_2004 $HOME/swmm4/build      # from the repo root; leaves the .o files there
export SWMM4_HOME=$HOME/swmm4                         # the folder that holds build/
```

`build_variant.sh` copies `build/` to `build_<name>/`, applies one sed patch to one file, and relinks.
The patches touch only those copies.

## Folders

| Folder | Run | Finding | What it shows |
|---|---|---|---|
| `shedqual/` | `sh shedqual/run.sh $SWMM4_HOME/build ../../WCH_2004` | 52 | SHEDQUAL solves subcatchment-to-subcatchment quality without decay and books decay anyway: BOD5 inlet load summation error 21.007% stock, 2.384% with `fix_shedqual.sed` |
| `tempk/` | `sh tempk/run.sh $SWMM4_HOME/build` | 53 | Temp KTYPE 5 drops EVAP records (GTCOLD.FOR 100, `.NE.` for `.EQ.`): 0 evaporation tables stock, 2 with `fix_ktype5.sed` |
| `strtps/` | `sh strtps/run.sh` | 55 | S/T in SI with particle sizes divides the viscosity by 929.03 every step (`LTM` is never set): 0% of TSS passes in SI, 40.4% in US and with `fix_vis.sed` |
| `combine/` | `sh combine/run.sh $SWMM4_HOME/build` | 56 | Combine stamps merged records with the first file's clock; records after it ends are dated 9999999 |
| `combine/down/` | `sh combine/down/run.sh $SWMM4_HOME/build` | 56 | Transport reading the merged files counts 4.5 times (A then G) and 0.75 times (G then A) the water |
| `rainuser/` | `sh rainuser/run.sh` | 57 | Rain IFORM 3 with the rainfall first stops on a read error; with `fix_first.sed` it reads, but field positions must skip the rainfall |
| `sediment/` | `sh sediment/run.sh` | 58 | A silted pipe keeps the circle tables: normal depth over the bed too deep (`normal.py` gives the true section) |
| `ogates/` | `bash ogates/run.sh` | 59 | A rectangular orifice gate rescales V by a stale area; outputs byte-identical with `fix_ogates.sed` |
| `dates/` | `sh dates/run.sh $SWMM4_HOME/build` | 60 | JDATE, KDATE, DATED on every day 1890-2110: 1900 and 2100 taken as leap years |
| `psi/` | `sh psi/run.sh` | 61 | Transport PSI logged on every call for six shapes against geometry; a full modified basket-handle conduit reads a stale DEPTH (NaN in the iteration), fixed by `fix_depth10.sed`. `bash psi/dpsi.sh` (63): the Newton slope DPSI is 1.95 times the geometry's for round-bottom conduits and 0.8% low for trapezoids; `fix_dpsi.sed` corrects both |
| `tidefile/` | `sh tidefile/run.sh` | 62 | A tide read from a file (NTIDE 6) has no date (`tjulday` is never set): the run stops at the file's first midnight; `fix_both.sed` (date and a double-precision clock) matches NTIDE 5 to 0.010 ft |

Stage 28:

| Folder | Run | Finding | What it shows |
|---|---|---|---|
| `finda/` | `sh finda/run.sh` | (cleared) | FINDA, flow ratio to area, lands on the shape tables of types 1 and 3-9 |
| `natural/` | `sh natural/run.sh` | (cleared) | A type 16 natural channel of four HEC-2 points routes like the type 13 trapezoid it describes |
| `transwq/` | `bash transwq/run.sh ../../WCH_2004` | 64-66 | The shipped linked-DO deck: QUALPARM's settling width carries the last call's depth (`fix_qualparm.sed`); per-element lines labeled F6 are rejected and F4 crashes the echo (`fix_f6.sed`); wind units (`fix_wind.sed`) |
| `m2inter/` | `bash m2inter/run.sh` | 67, 68 | Extran IM2 = 1 (M2/S2 correction) on three pipe networks: output equals IM2 = 0; a logging build shows the normal and critical depths it reads are zeros or another conduit's; RS2INTER returns 0.5 as called. Patches `fix_ynorm.sed` and `fix_s2.sed` are tested, not recommended |
| `b9/` | `bash b9/run.sh` | 69 | The B9 flow file (ASCII and binary) against Extran's outflow; the first record is dated 0/0/0, or a year early after a leap year (`fix_dates.sed`) |
| `slop/` | `bash slop/run.sh` | 70 | Transport with a closed loop of elements: the order error is printed, then the run crashes (`fix_reset.sed` stops it) |
| `wqsi/` | `bash wqsi/run.sh` | 66, 39 | The shipped linked-DO deck converted to SI: every quality sum equals the US run; only the wind Ka differs (0.632 against 2.281 per day) until the wind fix. Finding 39's patch on the same deck: NO3-N continuity -4.739% to -1.947% |
| `bridge_pier/` | `sh bridge_pier/run.sh` | 71 | Bridges with one pier: the program's own polygon printout shows the last cell losing its last bed point (108 ft2 for 144; 81.33 for 101.33); `fix_lastpt.sed` restores it |
| `combine/run_fix.sh` | `sh combine/run_fix.sh` | 56 | Finding 56's stamp patch (`fix_stamp.sed`): Transport reads 143,300 and 143,800 ft3 from the merged files against 143,139. Run `combine/run.sh` and `combine/down/run.sh` first |
| `pscale/` | `sh pscale/run.sh ../../WCH_2004 <january5_2003_examples>` | 72, 73 (ISOL 0-2) | Extran's alternative continuity check: FORMAT 7000 prints its percentage ten times too large (`scan.py` checks all 2,250 formats; `fix_scale.sed`); surcharged junctions add their correction to VOL on every iteration (`fix_vol_*.sed`). EXAM41 -352.37% printed, -0.18% patched; 2003 Extran decks compared. The 2003 decks are in SWMMBobSWMM6/1729-SWMM5-Models-2030 |
| `weirpulse/` | `sh weirpulse/sweep.sh`; `sh weirpulse/run.sh` | 74 | Test deck T2's overflow weir logged call by call: with the creek kept low and no gate, 28.17% of the water is lost when the crest is at the pipe crown; crest, manhole area, ISOL and step swept |
| `weir74/` | `sh weir74/run.sh` | 74 | A per-step water ledger for T2's overflow weir: 112,526 of 112,544 ft3 is lost in steps that end with the chamber flagged surcharged at its crown depth, where the routing skips it; a trial patch (`fix_drop.sed`) removes that loss but makes water when the manhole floods |
| `route45/` | `sh route45/run.sh <january5_2003_examples>` | 45 | A trial patch carrying ROUTE's unmet balance into the next step: lift-station decks close to under 0.3%, but TRANS37 goes from 2.5% to -17%; not offered |
| `earthinfo/` | `sh earthinfo/run.sh ../../WCH_2004` | 75, 76 | The EarthInfo samples printed in RAIN.doc.txt, raw and processed: processed files lose their first day (`fix_first_record.sed`); an hourly gage cannot be added to an existing file (`fix_hourly_check.sed`) |
| `weir74b/` | `sh weir74b/run.sh [january5_2003_examples]` | 74 | A fix: BOUND adds a weir's dQ/dH to the surcharge denominator only when the weir runs as an orifice; `fix_dqdh.sed` adds 1.5 Q/H for a free weir (ISOL 0, 1). T2 with the creek low: 7.06 to 32.88% lost becomes -0.03 to 0.52% for three weir types, four crests, manhole areas and a 1 s step; 162 of the 164 Extran decks of 2003 are unchanged, the other two move in the fourth figure |
| `dqdh/` | `sh dqdh/run.sh [january5_2003_examples]` | 74, 77 | The rest of the surcharge denominator, with ISOL 2 as the reference. `fix_dqdh_sub.sed` adds a drowned weir's submergence slope to weir74b's patch: T2 as made goes from 9.16% to -0.31% (ISOL 2: 0.30%). `fix_pump3.sed` adds an IPTYP 3 pump curve's slope: a pump in place of T2's weir loses 4.95-13.78% stock and -0.03 to 0.02% patched. 162 of the 164 Extran decks of 2003 unchanged |
| `surtol/` | `sh surtol/run.sh january5_2003_examples` | 78 | Every 2003 Extran deck as written and with ITMAX 300 and SURTOL a tenth of its own, under its own ISOL and with ISOL 0. 34 of 139 move by more than a point (20 worse, up to EXAM25A -3230 -> -5635%); 30 of the 34 have a conduit above its Courant step for over a minute, against 4 of the 76 decks that do not. Writes table.csv |
| `open36/` | `sh open36/run.sh january5_2003_examples` | 45, 74 | The items left open. TRANS37 under the finding 45 carry: -17% because Transport stores surcharge at the upstream element; at 10x and 100x the slope (no surcharge) the carry takes -5.61% to -1.50% and 0.79% to 0.009%. T2 with Villemonte submergence: not manhole area, not the weir top; ISOL 2 handles it; no 2003 weir uses ISUBEQ 1 |
| `stage37/` | `sh stage37/run.sh january5_2003_examples` | 45, 74 | SWMM5 5.2.4 takes a weir's dq/dh from the free flow before the Villemonte factor; `fix_dqdh_vil.sed` does the same for ISUBEQ 1: T2 at 10 s goes from 6.17% to 0.01% (peak within 0.06 ft of ISOL 2); a 1 s step still saws. The finding 45 carry on TRANS37, traced: it pins the downstream area at zero and the booked storage falls 51,000 ft3 short |
| `upbal/` | `sh upbal/run.sh january5_2003_examples` | 45 | **A fix.** At each of ROUTE's nine fallback returns, `fix_upbal_all.sed` moves the upstream area A12 by the residual over DXDT*(1-WT), which closes the four-point balance exactly (Lean `Stage31.upbal_closes`). 2003 Transport decks: 19 runs change, 18 closer to zero, median 0.701% to 0.057%, no summary-table value moves 1%; TRANS37 variants -0.162% to 0.104%; lift decks with finding 44's patch -0.014% to 0.003%. Writes table.csv |
| `stage38/` | `sh stage38/run.sh` | 74 | Villemonte on T2: SWMM5's weir under-relaxation, and a straight tail to zero above a depth ratio of 0.95 (a trial; it changes the weir law near equal heads). The tail removes the 1 s sawtooth: ungated runs -0.37% to 0.04% |
| `trans22/` | `sh trans22/run.sh january5_2003_examples` | 79 | **A fix.** TRANS22 (0.01 cfs in 4-5.5 ft sewers) reports -135.9% because NEWTON returns without taking its last step, leaving an imbalance up to EPSIL times its slope in units of the full flow, every step. `fix_newton.sed` takes the step: TRANS22 no longer depends on EPSIL; with `upbal/`'s fix the 2003 Transport median goes from 0.701% to 0.021%, 19 of 19 changed runs closer, no printed peak moving 1% |

Helpers: `deck.py` (Runoff decks), `extran/xdeck.py` (Extran decks), `tstor/tdeck.py` (Transport decks).

AI use: the decks, scripts and patches were written by Claude (Anthropic) working with Bob Dickinson,
and every number in the results files comes from running the compiled engine. Bob is responsible for
what is published.
