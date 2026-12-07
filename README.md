# piped_MPD

In short, this is a VERY work in progress R project that uses a master excel datasheet containing MPD infiltrometer data to compute K_sat and C values.

This project uses the targets R package. If you are not familiar, the documentation for running targets scrips can be found here: https://books.ropensci.org/targets/. The gist is you should run the whole "_targets.R" script, then run "targets::tar_make()" in the console everything will run--assuming that all the prerequisites are in place.

Fill out the data_template.xlsx with you data and drop it in "_inputs/_measurements", deleting whatever data is already in there. Ksats are produced in _data-outputs.

README WIP...