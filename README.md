# PENSIFORM

Defined Benefit (DB) pension plan administration subledger.

Computes accrued benefits under final-average-pay and cash-balance formulas,
applies vesting schedules, converts to optional forms (single-life,
joint-and-survivor, period-certain), determines lump-sum equivalents under
IRC §417(e)(3), splits benefits per QDRO, computes PBGC premiums (flat-rate
and variable-rate), and posts to the general ledger.

## Modules

| Program   | Purpose                                                          |
|-----------|------------------------------------------------------------------|
| PENSEDIT  | Inbound participant / payroll record validation                  |
| PENSACCR  | Accrued benefit accrual (FAP & cash balance)                     |
| PENSVEST  | Vesting schedule application (cliff 5-yr, graded 3-7)            |
| PENSJSA   | Optional form factor (50%/75%/100% J&S, 10C&C)                   |
| PENSLMP   | Lump-sum present value under §417(e) segment rates               |
| PENSQDRO  | QDRO benefit split (shared-interest / separate-interest)         |
| PENSPBGC  | PBGC flat & variable-rate premium computation                    |
| PENSGL    | GL hand-off (benefit liability, service cost, expected return)   |

## Files

* `PARTMAST` (KSDS) — participant master, key=SSN
* `PAYHIST`  (ESDS) — historical pensionable earnings
* `BENPAID`  (KSDS) — benefit payments in pay status
* `RATETBL`  (KSDS) — IRS §417(e) segment rates by month
* `MORTABL`  (KSDS) — mortality table (PRI-2012 + MP-2021 projection)
* `GLFEED`   (QSAM) — output GL postings

## Build

Standard z/OS COBOL V6.3, DB2 not required. Compile with NUMPROC(NOPFD),
ARITH(EXTEND), TRUNC(BIN), OPTIMIZE(2). DD layout in `jcl/PENSDLY.jcl`.

## Domain notes

ERISA §204(b), IRC §401(a)(9) RMD, §415(b) limits, §417(e) lump-sum floor,
PBGC §4006 premium rules, REA-1984 J&S, QDRO under §414(p).
