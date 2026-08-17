# Inspect entity-axis vs record-axis multiple-cause fields for homicide deaths, 2024.
#
# Entity axis  = conditions as the certifier wrote them, position preserved.
#                econdp_N = part/line (1-5 = Part I lines a-e, 6 = Part II)
#                econds_N = sequence within that line
#                enicon_N = the ICD-10 code
# Record axis  = NCHS's standardized set after ICD-10 selection/linkage/modification.
#                record_N, position discarded, record_1 == ucod.
#
# Labels in icd10_labels_homicide.csv are abbreviated ICD-10 titles for
# eyeballing only -- not authoritative, and they cover ~93% of codes seen in
# homicide records. Unlabelled codes print as <no label> rather than blank.

library(data.table)

proj <- "C:/Users/CarolXu/OneDrive - Cato Institute/Desktop/NVSS Violent Victimization"
csv  <- file.path(proj, "data/input/mortality2024us.csv")
labs <- fread(file.path(proj, "data-code/icd10_labels_homicide.csv"),
              colClasses = "character")

N_EXAMPLES <- 6

# ---- read only what we need ------------------------------------------------
ent_cols <- c(sprintf("econdp_%d", 1:20),
              sprintf("econds_%d", 1:20),
              sprintf("enicon_%d", 1:20))
rec_cols <- sprintf("record_%d", 1:20)
keep     <- c("ucod", "mandeath", "sex", "ager27", "eanum", "ranum",
              ent_cols, rec_cols)

d <- fread(csv, select = keep, colClasses = "character", showProgress = FALSE)

# ---- homicide: underlying cause X85-Y09 ------------------------------------
hom_pre <- c(sprintf("X%02d", 85:99), sprintf("Y%02d", 0:9))
h <- d[substr(ucod, 1, 3) %chin% hom_pre]
cat(sprintf("homicide records in 2024: %s\n\n", format(nrow(h), big.mark = ",")))

# ---- pull the code blocks out of one row ------------------------------------
part_lab <- c("1" = "I(a)", "2" = "I(b)", "3" = "I(c)",
              "4" = "I(d)", "5" = "I(e)", "6" = "II ")

label_of <- function(code) {
  out <- labs$label[match(code, labs$code)]
  fifelse(is.na(out), "<no label>", out)
}

entity_of <- function(row) {
  dt <- data.table(
    part = unlist(row[, sprintf("econdp_%d", 1:20), with = FALSE], use.names = FALSE),
    seq  = unlist(row[, sprintf("econds_%d", 1:20), with = FALSE], use.names = FALSE),
    code = unlist(row[, sprintf("enicon_%d", 1:20), with = FALSE], use.names = FALSE)
  )
  dt <- dt[nzchar(code)]
  dt[, `:=`(where = paste0(part_lab[part], ".", seq), label = label_of(code))]
  dt[, .(where, code, label)]
}

record_of <- function(row) {
  dt <- data.table(
    pos  = 1:20,
    code = unlist(row[, sprintf("record_%d", 1:20), with = FALSE], use.names = FALSE)
  )
  dt <- dt[nzchar(code)]
  dt[, label := label_of(code)]
  dt[, .(pos, code, label)]
}

# ---- print a few side by side ----------------------------------------------
set.seed(20240817)
ex <- h[sample(.N, N_EXAMPLES)]

for (i in seq_len(nrow(ex))) {
  row <- ex[i]
  e <- entity_of(row)
  r <- record_of(row)

  cat(strrep("=", 78), "\n")
  cat(sprintf("ucod=%s (%s)  mandeath=%s sex=%s ager27=%s  eanum=%s ranum=%s\n\n",
              row$ucod, label_of(row$ucod), row$mandeath, row$sex,
              row$ager27, row$eanum, row$ranum))

  cat("  ENTITY AXIS (as certified)\n")
  e[, cat(sprintf("    %-7s %-6s %s%s\n", where, code, label,
                  fifelse(code %chin% r$code, "", "   <- dropped by record axis")),
          sep = "")]

  cat("\n  RECORD AXIS (standardized)\n")
  r[, cat(sprintf("    %-7s %-6s %s%s\n", paste0("#", pos), code, label,
                  fifelse(code %chin% e$code, "", "   <- created by linkage")),
          sep = "")]

  dup <- e$code[duplicated(e$code)]
  if (length(dup)) cat(sprintf("\n  note: repeated in entity axis, collapsed: %s\n",
                               paste(unique(dup), collapse = ", ")))
  cat("\n")
}
