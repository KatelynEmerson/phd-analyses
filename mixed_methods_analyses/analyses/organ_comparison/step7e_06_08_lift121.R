# 30 Nov 2026 (KE): 06-08, read with the playing: the hands' lift into the MI 121/1 chord, time into it, and its onset and release spread, for all players.
# Uses the setup of step7e_group_readings.R, through the helper functions (the pseudonymised-ID block sits above the old line 43).
# Release spread and the all-voice silence are distorted by notes held through (not used).
gr_src <- readLines("analyses/organ_comparison/step7e_group_readings.R")
eval(parse(text = gr_src[seq_len(grep("^## ---------------- extra inputs", gr_src)[1] - 1)]))
mv <- "MI"
g <- function(p, o) {
  b120 <- sapply(c("120/1","120/2","120/3"), function(x) SPAN(p,o,mv,x,sprintf("120/%d", as.numeric(substr(x,5,5))+1)))
  c(into = SPAN(p,o,mv,"120/4","121/1"), b120 = median(b120, na.rm = TRUE),
    gap = GAP(p,o,mv,"121/1"), lift = { l <- HL(p,o,mv,"121/1","121/1"); if (length(l)) median(l) else NA }, ulift = UH(p,o,mv),
    on = SPR(p,o,mv,"121/1"), uon = USPR(p,o,mv), off = SPR(p,o,mv,"121/1","off"), uoff = USPR(p,o,mv,"off"))
}
for (o in c("Q","E")) {
  pl <- unique(allnotes$performer[allnotes$organ == o & allnotes$movement == mv])
  m <- t(sapply(pl, function(p) g(p, o))); d <- m["06", ]; oth <- m[rownames(m) != "06", , drop = FALSE]
  med <- function(x) median(x, na.rm = TRUE); nn <- function(x) sum(!is.na(x))
  cat(sprintf("\n%s 06: time into 121/1 %.2f x basic (beats of 120: %.2f) | others: into %.2f, beats of 120 %.2f (n %d)\n", o, d["into"], d["b120"], med(oth[,"into"]), med(oth[,"b120"]), nn(oth[,"into"])))
  rk <- function(col, hi = TRUE) { v <- m[, col]; if (is.na(v["06"])) return("NA"); sprintf("%d of %d", sum(if (hi) v > v["06"] else v < v["06"], na.rm = TRUE) + 1, nn(v)) }
  cat(sprintf("   into/beats-of-120 ratio: 06 %.2f; others' median %.2f; rank %s (1 = most time)\n", d["into"]/d["b120"], med(oth[,"into"]/oth[,"b120"]), { v <- m[,"into"]/m[,"b120"]; if (is.na(v["06"])) "NA" else sprintf("%d of %d", sum(v > v["06"], na.rm=TRUE)+1, nn(v)) }))
  cat(sprintf("   silence before 121/1 (beyond written): %s ms; others' median %.0f ms (n %d); rank %s\n", round(1000*d["gap"]), 1000*med(oth[,"gap"]), nn(oth[,"gap"]), rk("gap")))
  cat(sprintf("   hands' lift into 121/1: %s ms (his usual %s ms); others' median %.0f ms (n %d); rank %s\n", round(1000*d["lift"]), round(1000*d["ulift"]), 1000*med(oth[,"lift"]), nn(oth[,"lift"]), rk("lift")))
  cat(sprintf("   onset spread at 121/1: %s ms (his usual %s ms); others' median %.0f ms; release spread: %s ms (his usual %s ms); others' median %.0f ms\n",
    round(1000*d["on"]), round(1000*d["uon"]), 1000*med(oth[,"on"]), round(1000*d["off"]), round(1000*d["uoff"]), 1000*med(oth[,"off"])))
}
