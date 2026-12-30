# SORTN sorts each row in numeric SAS order.
sas_call_sortn(a = c(3, 1), b = c(2, 4))
# SORTC sorts character columns per row; MISSING sets them to missing.
sas_call_sortc(a = c("b", "a"), b = c("a", "b"))
sas_call_missing(a = c(1, 2), b = c("x", "y"))
