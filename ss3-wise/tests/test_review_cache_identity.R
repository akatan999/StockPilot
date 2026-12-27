source('ss3-wise/workflows/R/cache.R')
local({
  root <- tempfile('review-input-'); dir.create(root); on.exit(unlink(root,recursive=TRUE))
  dir.create(file.path(root,'Retrospective'))
  main <- file.path(root,'Report.sso'); peel <- file.path(root,'Retrospective','Report.sso')
  writeLines('main',main); writeLines('peel',peel)
  fingerprint <- function() ss3_cache_fingerprint(root,packages=character())$key
  first <- fingerprint(); writeLines('changed main',main); second <- fingerprint()
  writeLines('changed peel',peel); third <- fingerprint()
  stopifnot(length(unique(c(first,second,third)))==3L)
  cat('PASS: main assessment and retrospective changes invalidate review fingerprints.\n')
})
