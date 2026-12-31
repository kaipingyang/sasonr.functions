# EXIST() asks the membership source the caller supplies. The member names
# are LIB.MEMBER, upper case.
members <- c("WORK.MYDATA")
sas_fn_exist("mydata", members = members)
sas_fn_exist("missing", members = members)

# The membership source can also be a function(name, type) returning TRUE/FALSE.
sas_fn_exist("work.mydata", members = function(name, type) name == "WORK.MYDATA")
