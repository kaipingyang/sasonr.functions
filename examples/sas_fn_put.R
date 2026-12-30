# PUT: each call is explained above it and followed by its result

# PUT formats 3.14159 with the w.d format 8.3: rounded to 3 decimals,
# right-aligned in 8 columns.
sas_fn_put(3.14159, sas_fmt("8.3")) # put(3.14159, 8.3) = "   3.142"

# The Z5. format pads the number with leading zeros to width 5.
sas_fn_put(42, sas_fmt("z5.")) # put(42, z5.) = "00042"

# The COMMA10. format inserts thousands separators, right-aligned in 10
# columns.
sas_fn_put(1234567, sas_fmt("comma10.")) # put(1234567, comma10.) = " 1,234,567"

# A missing value is written as a period; for a w.d format it sits where the
# decimal point would be.
sas_fn_put(NA_real_, sas_fmt("8.2")) # put(., 8.2) = "     ."

# The character format $5. writes 'ab' in a 5-character field, padded with
# trailing blanks.
sas_fn_put("ab", sas_fmt("$5.")) # put('ab', $5.) = "ab"
