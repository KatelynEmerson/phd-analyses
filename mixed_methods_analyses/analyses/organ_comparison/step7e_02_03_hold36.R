# 30 Nov 2026 (KE): 02-03, the 36/1 chord held before the tenor E (36/1.25), read with the playing for all players.
# Time from 36/1 to the tenor E (written: a semiquaver) as a multiple of the written length at the player's basic pace.
# Uses the setup of step7e_group_readings.R, through the helper functions (the pseudonymised-ID block sits above the old line 43).
# Prints the values quoted in step7e_setO_claims.R.
gr_src <- readLines("analyses/organ_comparison/step7e_group_readings.R")
eval(parse(text = gr_src[seq_len(grep("^## ---------------- extra inputs", gr_src)[1] - 1)]))
a <- ob("542a","36/1")
hold <- function(p,o) { d <- allnotes %>% filter(performer==p, organ==o, movement=="542a")
  t0 <- d$onset_sec[abs(d$onset_beat-a)<1e-6]; t1 <- d$onset_sec[abs(d$onset_beat-(a+0.25))<1e-6 & d$pitch_score==52]
  t2 <- d$onset_sec[abs(d$onset_beat-(a+0.375))<1e-6]
  if (!length(t0) || !length(t1)) return(c(NA,NA,NA)); mb <- MB(p,o,"542a")
  c(sec=min(t1)-min(t0), x_written=(min(t1)-min(t0))/(0.25*mb), next_semi=if (length(t2)) (min(t2)-min(t1))/(0.125*mb) else NA) }
for (o in c("E","Q")) {
  pl <- unique(allnotes$performer[allnotes$organ==o & allnotes$movement=="542a"])
  m <- t(sapply(pl, function(p) hold(p,o))); colnames(m) <- c("sec","x_written","next_semi")
  b <- m["02",]; ok <- !is.na(m[,"x_written"])
  cat(sprintf("%s 02: 36/1 to tenor E %s ms = %.2f x the written semiquaver (next semiquaver %.2f x written); others' median %.2f x (n = %d); rank %d of %d (1 = longest)\n",
    o, ifelse(is.na(b[1]),"NA",sprintf("%.0f",1000*b[1])), b[2], b[3], median(m[ok & rownames(m)!="02","x_written"]), sum(ok)-1, sum(m[ok,"x_written"]>b[2])+1, sum(ok)))
  cat("   all players (x written):", paste(sprintf("%s %.1f", rownames(m)[ok], m[ok,"x_written"])[order(-m[ok,"x_written"])], collapse=", "), "\n")
}
