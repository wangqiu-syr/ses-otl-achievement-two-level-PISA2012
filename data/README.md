# data/

Everything in this folder except this README is ignored by git (see `/.gitignore`). The PISA 2012 data are © OECD and are not redistributed here.

## Expected layout

```
data/
  raw/
    pisa2012/
      user_sav/        US_PISA_2012_STSCH.sav, the US extract (student file merged with school file)
  derived/             analysis files written by R/b_01_prepare_pisa2012.R and the paper2/ scripts (rebuildable)
```

## The PISA 2012 file

`data/raw/pisa2012/user_sav/US_PISA_2012_STSCH.sav` is a US extract of the PISA 2012 international database: the student questionnaire file merged with the school questionnaire file by `SCHOOLID`, with 4,978 students in 162 schools.

- **To rebuild it:** download the PISA 2012 student and school questionnaire files from the PISA 2012 database page on oecd.org, keep `CNT == "USA"`, merge the school records onto the student records by `SCHOOLID`, and save the result as SPSS.
- **To check it:** its SHA-256 must be `b95b4160d190569961e8d98ebe8dcc8e6ee319fa7ea9532ee7d3de0138fcc818` (16,711,410 bytes). `R/b_01_prepare_pisa2012.R` checks this before it builds anything.

Then run, in R from the repository root: `source("R/b_01_prepare_pisa2012.R"); b01_main()` (see the README's *Instructions*).
