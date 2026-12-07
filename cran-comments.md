This is a resubmission. In this version we have:

* Rewritten the Description so it no longer starts with "Tools for".
* Replaced print() calls for status output with message(); functions
  now return objects (e.g. clusters_barplot() invisibly returns the
  cluster sizes) instead of printing them.
* Reset graphical parameters with on.exit() immediately after par()
  in ellipsis_plot() and wordcloud().
* Removed set.seed() from all functions; seeds are now set only in
  examples and the vignette.

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.
* Possibly misspelled words in DESCRIPTION: 'Dufrene' and 'Gauch' are
  author surnames in the method references.
