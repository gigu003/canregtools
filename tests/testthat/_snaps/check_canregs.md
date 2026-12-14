# whole-year outages are summarized once and retain record references

    Code
      print(result)
    Output
      Registry table and population completeness
      Tables: 4 checked; 1 missing; 0 malformed.
      Source-years: 1 checked; 1 without population.
      Cancer registry validation
      - Error groups: 1
      - Warning groups: 1
       regicode year component   variable severity n_issues
         410103 2021       POP rks, death    error        1
         410103 <NA>    canreg    SFcases  warning        1
                                                            message
       Population data are absent for year 2021; cases are present.
                              Missing required components: SFcases.

# compact issues preserve independent population errors and table output is available

    Code
      check_canregs(x, compact = NA)
    Condition
      Error:
      ! `compact` must be TRUE or FALSE.

---

    Code
      check_canregs(x, type = "records")
    Condition
      Error:
      ! `check_canregs()` checks completeness only; use `validate_cases()` for record checks.

