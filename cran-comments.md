# Submission comments

This submission (v4.5.1) contains two critical bug fixes. One bug involved 
an error when the fitted model did not converge and bootstrap samples were 
called for. The second involved the examples in integrateNumeric failing 
when cbind.units was called. This fix addresses the issue in the current
check_results_Rdistance.html

# Current submission

* 4.5.1

# Prior submission

* 4.5.0   

# Local Check

R CMD check --as-cran results

No ERRORs or WARNINGs. 

local environment:
Windows 11 Pro
R.version.string = "R version 4.6.0 (2026-04-24 ucrt)"

# Rhub Checks (via Github actions)

No ERRORs or WARNINGS with current R version on Linux, MACOS, and Windows.

# Spelling

All words identified by spelling::spell_check_package() are R code 
(in documentation) or names. I do not consider any of the list to 
be miss-spellings.


# Downstream dependencies

None known
