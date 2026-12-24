library(rvest)
r = read_html(
 "http://cfconventions.org/Data/cf-standard-names/34/build/cf-standard-name-table.html")
tb = html_table(r, fill = TRUE)
library(units)
cf_units = tb[[3]][2][[1]]
names(cf_units) = substr(tb[[3]][1][[1]], 1, 50)
# does the package understand them? (any known unit is convertible to itself)
all(ud_are_convertible(cf_units, cf_units))
