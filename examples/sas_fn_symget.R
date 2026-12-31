# SYMGET: each call is explained above it and followed by its result

# SYMGET returns the value of the macro variable mv, supplied by the caller.
sas_fn_symget("mv", c(mv = "hello")) # symget('mv') = "hello"

# Macro variable names are not case sensitive.
sas_fn_symget("MV", list(mv = "hello")) # symget('MV') = "hello"

# The caller resolves the scope: an environment of values works as well.
values <- new.env(parent = emptyenv())
values$mv <- "hello"
sas_fn_symget("mv", values) # symget('mv') = "hello"

# A name with a leading blank is invalid, so the result is blank (with a note
# in the log).
sas_fn_symget(" mv ", c(mv = "hello")) # symget(' mv ') = ""
