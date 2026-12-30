# INPUT: each call is explained above it and followed by its result

# INPUT reads the character value '123' with the numeric informat 8. and
# returns the number 123.
sas_fn_input("123", sas_fmt("8.")) # input('123', 8.) = 123

# With informat 4.2 and no decimal point in the data, the last 2 digits are
# taken as decimals: 12.34.
sas_fn_input("1234", sas_fmt("4.2")) # input('1234', 4.2) = 12.34

# The COMMA informat removes the commas before reading the number.
sas_fn_input("1,234", sas_fmt("comma8.")) # input('1,234', comma8.) = 1234

# The ?? modifier suppresses the invalid-data note and the error flag; the
# unreadable value gives missing.
sas_fn_input("abc", sas_fmt("8."), qq = "??") # input('abc', ?? 8.) = .

# The character informat $3. reads only the first 3 characters.
sas_fn_input("abcdef", sas_fmt("$3.")) # input('abcdef', $3.) = "abc"
