# EXIST() looks in the WORK environment passed as .work. The data set is
# invented.
work <- new.env(parent = emptyenv())
work$mydata <- data.frame(x = 1)
sas_fn_exist("mydata", .work = work)
sas_fn_exist("missing", .work = work)
