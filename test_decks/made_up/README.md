# Made-up SWMM 4.4H Extran test decks

Ten small Extran models, each built around one device that a finding in
"SWMM 4.4H in Lean: running findings" is about. None of the 276 decks in
the 1729 corpus folder `january5_2003_examples` that run on this engine
uses an end-contracted weir, a power-function storage junction or ISOL 2,
and the few that use the other devices never reach the conditions that
make the findings large. These decks do.

They are made up: the networks, elevations and storms are invented to look
like ordinary work (a CSO chamber, a relief weir to a creek, a detention
pond, a lift station), not taken from any real system. US customary units.

| Deck | What it is | Finding |
|---|---|---|
| T1 | CSO chamber: interceptor to the plant, transverse overflow weir to the river, 2 end contractions | 14 |
| T1_ctl | The same weir with no end contractions (control) | 14 |
| T2 | Sewer relief weir with a flap gate into a creek; a creek flood arrives after the sewer peak and rises above the crest | 15 |
| T3 | Detention pond, 0.5 to 2.5 ac over 10 ft as a 2-point stage-area table; orifice plus spillway weir | 29, 30 |
| T3_11 | The same pond as an 11-point table | 29, 30 |
| T4_ft2 | The pond as a power function, coefficient 8712 ft2 per ft | 31 |
| T4_ac | The same, with the coefficient entered as 0.2 (acres per ft, as the E2 table lines take) | 31 |
| T5_x | Lift station: three subdivisions into an off-line type 1 wet well (400 ft3 at the start), force main to a manhole, ISOL 0 | 33, 34 |
| T5_z | The same lift station under ISOL 2 | 32 |
| T6 | In-line type 2 pump at a 150 ft2 wet well, rates 1, 3 and 6 cfs, draining after the storm | 35 |

## Results

Stock is this repository built with `build_swmm44h.sh`. Patched is the same
build with every patch adopted in the findings document except the two it
withdrew (12 and 22). The full output, with every outfall volume and link
peak, is in `results_stock_vs_patched.txt`.

| Deck | Continuity %, stock | Continuity %, patched | What changes |
|---|---|---|---|
| T1 | -2251.92 | -0.02 | Stock runs the weir backwards (peak -632 cfs), floods the chamber at ground level and reports 23.6 million ft3 leaving there; patched spills 66.7 cfs to the river |
| T1_ctl | -0.01 | -0.01 | Nothing; end contractions are the whole difference |
| T2 | 9.16 | 3.09 | Stock passes the creek backwards through the gate (-151 cfs) and floods the chamber with 313,000 ft3; patched holds the gate shut. Patched still shows one-step weir pulses up to 468 cfs near 3.5 h, not traced |
| T3 | -6.19 | -0.04 | Volume bookkeeping only; flows and stages identical |
| T3_11 | -0.13 | -0.04 | The same with a finer table |
| T4_ft2 | -0.02 | -0.02 | Nothing |
| T4_ac | -487.19 | -487.19 | No patch: 0.2 is read as ft2 per ft, the pond is 1/43,560 of its size and floods |
| T5_x | -1.03 | -0.05 | Alternative check -9.02 to -0.09; force-main peak 5.18 to 4.74 cfs |
| T5_z | -0.45 | 0.06 | Pump peak 4.48 to 5.0 cfs |
| T6 | -4.23 | -4.23 | No patch adopted for finding 35 |

## How to run

```sh
sh ../../build_swmm44h.sh ../../WCH_2004 /tmp/stock
sh run.sh /tmp/stock                  # stock against itself
sh run.sh /tmp/stock /tmp/patched     # stock against any other build
python3 make_decks.py                 # rewrites the ten .dat files
```

`make_decks.py` writes the decks with `xdeck.py`; `compare.py` reads two
Extran reports and prints continuity, the alternative continuity check,
volume at each outfall or flooded junction, and the peak flow of every link
(weirs, orifices and pumps get 9xxxx numbers in the report).

## What these decks do not show

- They are invented networks, checked only against the engine's own
  continuity and against the same deck with the device changed. No
  measurement or other engine was used.
- T2 still has an untraced problem after the gate patch.
- T6 shows the type 2 error only with a 5 cfs storm and 1/3/6 cfs steps;
  a 3 cfs storm with 0.5/2/4 cfs steps gives 0.34%.

## AI use

Claude (Anthropic) designed and wrote these decks, the scripts and this
README, ran them on the stock and patched builds and wrote the tables from
those runs, at Bob Dickinson's request. Bob is responsible for what is
published.
