"""Free-form Fortran source-form limits.

Free-form Fortran source ends at column 132. Past that column a compiler
is free to ignore what it reads. Capgen therefore has to treat 132 as a
hard limit for input: ``ccpp_validator`` checks every Fortran file it is
asked to parse against the limit before parsing it, so capgen never reads
text the compiler will not see.

For output, the Fortran writer in fortran_lines.py uses a smaller limit
(GENERATED_MAX_COLUMNS) than the hard limit below (FREE_FORM_MAX_COLUMNS).
"""

FREE_FORM_MAX_COLUMNS = 132

GENERATED_MAX_COLUMNS = 120
