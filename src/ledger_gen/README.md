# Ledger code generator

The ledgers (tickets A-13 and A-14: `notes/153_A-13_carbon_ledger.md`, `notes/154_A-14_nitrogen_water_ledgers.md`) are an opt-in bookkeeping layer in the model. When `ledger.prm` is in a run's parameter folder, the model writes every carbon, nitrogen and water pool, and every movement into, out of and between them, to `ledger_c.out`, `ledger_n.out` and `ledger_w.out` each week, so you can check that the books balance. They change no model computation: with the ledgers on or off, the ordinary outputs are byte-identical to the uninstrumented build (`notes/153` §6.1, `notes/154`).

## Generated files: do not edit by hand

`src/ver5c/ledger.f` and `src/ver5c/lgc.inc` are **generated** by `gen_lgc.R` in this folder, and so are `items.csv` and the three column dictionaries `columns_c.csv`, `columns_n.csv`, `columns_w.csv` here. Edit the inputs instead:

| Input | What it holds |
|---|---|
| `lgc_items.spec` | the carbon item table: one line per ledger column (or per family of columns) |
| `lgn_items.spec` | the nitrogen item table |
| `lgw_items.spec` | the water item table |
| `gen_lgc.R` (the `ACCOUNTS` and `ROUTINES` tables at its top) | each account's pools, units, file, totals, row layout version and bracketed routines. The version (`ver`, with an optional `ver_note`) is the first field of every row the account writes: carbon is 2 since ticket C-5 (`notes/210`), nitrogen and water are 1. Raise it whenever an item's place in `MODEL` changes, and add the superseded rows to `.SV_LG_LEGACY` in `R_pkg/R/savanna_audit_ledger.R`, so that older ledger files are still read with the classing they were written under |
| `parts/ledger_a.f`, `parts/ledger_b.f` | the hand-written ledger routines, before and after the generated routines |
| `parts/lgc_head.inc`, `parts/lgc_tail.inc` | the hand-written include file, before and after the generated item codes |

The generator assembles:

- `ledger.f` = `parts/ledger_a.f` + four generated routines + `parts/ledger_b.f`. The generated routines are `lgctab` (the item table, one `call lgcde(...)` per column of all three accounts), `lgcacs` (each account's layout), `lgchdr` (the header line of each file) and `lgcnfm` (which nitrogen family is booked beside which carbon family).
- `lgc.inc` = `parts/lgc_head.inc` + the item codes (`lgc_ni`, the per-account counts, the row-buffer size `lgc_nrvmx` and the named `parameter`s) + `parts/lgc_tail.inc`
- `items.csv` = the carbon item table as data: `code,name,kind,src,dst,xc,cv,pw` (kept unchanged from A-13; new code should read `columns_c.csv`)
- `columns_<a>.csv` = one row per output column of `ledger_<a>.out`, in file order: `pos, name, group, code, kind, src_pool, dst_pool, xc, conversion, weighted, unit, description, pool, plant_group, src_cols, dst_cols, sums, sums_at`. `group` is one of `key, cover, stock, total, item, residual, routine, diagnostic, counter`; the item fields are empty for other groups. The last six fields (added in ticket A-LGH, `notes/160`) map the columns onto each other, so that a closure per pool, or a total, can be recomputed from a ledger file and its dictionary alone:
  - `pool`: for a stock column, the pool it belongs to (`PN` for `PN_H`, `PN_S`, `PN_T`); `plant_group`: `H`, `S` or `T` for a stock column of a plant pool and for an item written per functional group (`g` = 1 in the spec);
  - `src_cols`, `dst_cols`: for an item with a source (destination) pool, the stock columns that pool stands for, joined by `+` when the item moves their sum (an item written per group names its group's column, `G_LF_H` adds to `LF_H`; any other item on a plant pool names all three, `N_UPT2` adds to `PN_H+PN_S+PN_T`); empty for the water account's surface node `SURF`, which has no stock column;
  - `sums`: for a total, the stock columns it sums, joined by `+`; `sums_at`: `end of this step`, or `end of the previous step` for the start totals. Which pools each total sums is the `total_pools` table below `ACCOUNTS` in `gen_lgc.R`.

  No nitrogen or water item is written per functional group, so a nitrogen closure per functional group cannot be made from the file (the ledger closes on the group-summed pools). These six fields are written only to the dictionaries; the Fortran does not use them.

Because the item codes, the item table, the headers and the dictionaries all come from the same specs and tables, they cannot disagree. The files are written with LF line endings and a final newline.

## How to add or change an item

1. Edit a spec, a table in `gen_lgc.R`, or a part in `parts/`.
2. Regenerate, from the repo root in PowerShell (not MSYS bash):
   `Rscript src/ledger_gen/gen_lgc.R --write`
   (Without `--write` it writes into a temp folder, or into a folder you name: `Rscript src/ledger_gen/gen_lgc.R <folder>`. That is safe for a look.)
3. Rebuild: `mingw32-make checked` and `mingw32-make`.
4. Rerun the checks in `notes/153` §6 and `notes/154`: the ordinary outputs must be byte-identical to a matched control, and every ledger must still close.
5. Run the package tests. `R_pkg/tests/testthat/test-ledger-gen.R` fails if the committed files differ from what the generator produces, or if a header, a dictionary and the item table disagree.

A new column also needs a hook in the model routine that books it, so that the column gets a value. Every hook is guarded at its call site by one integer flag, so a run without `ledger.prm` skips it with one test, and a run with only some accounts on (`accounts` in `ledger.prm`) skips the hooks of the accounts that are off (ticket A-LGH part 2, `notes/160`):

| Guard | Used by a hook that books |
|---|---|
| `if(lgc_onc.ne.0)call ...` | carbon items only |
| `if(lgc_onn.ne.0)call ...` | nitrogen items only |
| `if(lgc_onw.ne.0)call ...` | water items only (including the water account's own landscape bracket, `lgcwro` and `lgcwrc`) |
| `if(lgc_oncn.ne.0)call ...` | carbon and nitrogen items: `lgcsv`, `lgcdf`, `lgcns1`, `lgcns2`, `lgcndv` |
| `if(lgc_on.ne.0)call ...` | every account: the brackets `lgcopn` and `lgccls`, and the end-of-step write `lgcstp` |

- The account is the account of the **item** the hook books (its code in `lgc.inc`: the carbon codes come first, then nitrogen, then water), never the file the hook sits in: `producer.f` holds a water hook (`W_WTUP`), `decomp.f` both carbon and nitrogen hooks.
- A hook that only notes a value for the next hook takes the account of the hook that uses the value: `lgcpre` (noted in `lgc_t1` for the `lgcdec`, `lgcinc` or `lgcwsk` right after it), `lgcwf0` (for `lgcwf1`), `lgcwnf` (for `lgcwsk`), `lgcsv` (for `lgcdf`, which books a carbon family and the nitrogen family `NPAIR` pairs with it) and `lgcns1` (for `lgcns2`).
- The brackets keep the global flag because they serve every account that is on, and because `lgcopn` sets the booking context (the cell, its facets, the weights) that every hook inside the bracket uses, including the hooks of an account that does not bracket that routine (the water item `W_WTUP` is booked inside `producer`, which only carbon and nitrogen bracket). Inside, `lgcopn` and `lgccls` take snapshots only for the accounts that are on and bracket the routine (`lgc_aon`, `lgc_rm`), as before.
- The flags are declared in `parts/lgc_tail.inc`, set by `lgcini` when it switches the ledgers on (`lgc_onc = lgc_aon(1)`, `lgc_onn = lgc_aon(2)`, `lgc_onw = lgc_aon(3)`, `lgc_oncn = 1` if carbon or nitrogen is on) and cleared by `lgcrst` and `lgcini` (`parts/ledger_a.f`). The ledger routines still return at once if `lgc_on` is 0 or their account is off, so a hook with too wide a guard costs time but books nothing. A hook with the **wrong** account's flag loses its bookings in a run where its own account is on and the wrong one is off, and books normally when both are on. A byte comparison against a matched control with only the hook's own account on shows it; `sv_check_ledger()` shows it through its bracket check (`BR_ULP`) if the hook lies inside a bracket of its account, but, as the check stood in A-LGH part 2, not through the closure rows, which checked only the printed residuals' arithmetic. A lost transfer between two pools cancels in `CLOSE`; a lost external input or output does not: the reviewer's positive control (rain never booked in a water-only run) left `CLOSE` equal to the whole rainfall and still passed (`notes/160` parts 2 and 3; part 3 adds rows that judge the size of the residuals).
- A new hook must use the flag of its item's account. No test checks this automatically; A-LGH part 2 checked all 309 guards against the item codes with a script (`notes/160`).

## The one model function the ledger calls

The ledger routines read the model's state from its COMMON blocks and call none of its routines, with one exception: the water account weights each facet's depths by the facet's cover, and takes that cover from the model's own function `cvrfac` (`src/ver5c/CVRFAC.F`), at four places in `parts/ledger_b.f` (`lgcslw`, `lgcopn`, `lgcwrc`, `lgcwf1`). This is safe because `cvrfac` is read-only (A-LGH part 2, `notes/160`):

- For facet 1, 2 or 3 it returns `1 - wdcvr - shcvr`, `wdcvr` or `shcvr` of the sub-area (`CVRFAC.F:5-11`; the two arrays are COMMON in `grdvar3.inc`). It calls no routine and writes no COMMON variable and no argument.
- The build's `-fno-automatic` makes local variables static, so a saved local could carry one call's value into the next. `cvrfac` has no local apart from its result, and the compiled code does not keep the result in static storage: it returns it in a register (production and checked builds) or holds it on the stack (strict build). The only static it touches is the recursion flag that `-fcheck=all` adds, set on entry and cleared again before every return (disassembly of `CVRFAC.o` in all three builds).
- The ledger calls it only for facets 1 to `nfacet`, and `lgcini` refuses `nfacet` above 3, so every call takes one of the three branches that set the result.

A copy of the rule inside the ledger was considered and not made: the copy would have to be kept in step with `cvrfac` by hand and would drift, silently, if the model's cover rule ever changed, whereas calling the function keeps the water ledger's weights the ones the model itself uses. If `cvrfac` ever gains a side effect (a write to a COMMON variable or a saved local), this exception must be revisited.

## The specs' columns

Blank lines and anything after `#` are ignored. Text after the first `|` on a line is the column's description in the dictionary (it must not contain `#`). An ordinary line has nine fields before the `|`:

| Field | Meaning |
|---|---|
| `param` | short code; the generator declares `lgc_<param>` as the item code (column number) of the line's first column. `-` means no named code. Codes are numbered across the three specs in the order carbon, nitrogen, water, so `param` names must be unique across all three. |
| `column_name` | the column name in the ledger file (at most 12 characters, including any `_H`/`_S`/`_T` suffix) |
| `kind` | `T` transfer (source to destination pool), `D` decrement (source pool), `C` increment (destination pool), `U` unbooked change (destination pool), `F` facet move (destination pool, signed), `X` external flux (no pool), `I` information (no pool) |
| `src` | source pool number of the account (0 = none) |
| `dst` | destination pool number of the account (0 = none) |
| `xc` | coefficient of the item in the external-flux sum used by the balance check (`MODEL`): 1, -1 or 0 |
| `cv` | conversion of the model's amount: carbon `b` biomass (x 0.4) or `c` carbon (x 1); nitrogen `n` (x 1); water `w` (x 1) |
| `pw` | 1 = the amount is already weighted (not multiplied again); 0 = it is multiplied by the sub-area cover (carbon, nitrogen) or by the facet's cover x the sub-area cover (water) |
| `g` | 1 = one column per functional group (`_H` herb, `_S` shrub, `_T` tree); 0 = a single column |

Pools, by account (pool numbers in the order listed):

- carbon: 1 LF, 2 ST, 3 CW, 4 FR, 5 CR, 6 CN, 7 RS, 8 SD, 9 FS, 10 FT, 11 SB (plant pools); 12 MET1, 13 MET2, 14 STR1, 15 STR2, 16 SOM1_1, 17 SOM1_2, 18 SOM2, 19 SOM3, 20 FBL, 21 CWL, 22 CRL (litter and soil pools); 23 OR (the orphan account).
- nitrogen: 1 PN, 2 DN, 3 FSN, 4 FTN, 5 SBN (plant N); 6 MIN1, 7 MIN2, 8 MIN3 (mineral N), 9 METN1, 10 METN2, 11 STRN1, 12 STRN2, 13 S1N1, 14 S1N2, 15 S2N, 16 S3N, 17 FBLN, 18 CWLN, 19 CRLN; 20 ORN (the orphan account).
- water: 1 SW1, 2 SW2, 3 SW3 (soil layers), 4 SNOW, 5 FLOWIN (lateral inflow in transit); 6 SURF (the surface partition node: not a model variable, stock 0).

Family lines make many columns at once:

| Line | Makes |
|---|---|
| `FAM param prefix U` | one column per plant pool, `prefix_<pool>`, kind `U`, destination = the plant pool |
| `FAM param prefix O` | one column per plant pool, kind `T`, from the plant pool to the orphan account |
| `FAMTS param prefix` | one column per pool except the orphan account, kind `F`, destination = the pool |
| `FAMW param prefix` | water: one column per stock pool, kind `U`, pre-weighted |
| `PN param prefix` | two `I` columns, `prefix_POS` and `prefix_NEG` |
| `NPAIR cfam nfam npn` | nitrogen only, no column: family `nfam` (and its `PN` pair `npn`, or `-`) is booked beside the carbon family `cfam` at the same save-and-difference sites |

Family columns have `xc` 0 and, except as stated, `pw` 0 and the account's default conversion. `lgc_<param>` is the code of the family's first column.
