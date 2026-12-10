################################################################################
# Module: Stat_Plot
#
# Allow users to see the Volcano plot of their results
################################################################################

# Volcano palette. The interactive plotly plot (add_volcano_labels()) and the
# static ggplot export (plotVolcano()) both read it, so a feature keeps the same
# colour on screen and in the PDF.
#
# Colour encodes SIGNIFICANCE first and direction second:
# only points clearing the shared cutoff (stat_params[[ome]]$stat / $cutoff) get
# red or blue, everything else stays grey. Direction alone never colours a point.
.volcano_cat_colors <- c(
  "Down-regulated" = "blue",
  "Up-regulated"   = "red",
  "Insignificant"  = "gray80"
)

# Map (significance, direction) onto the palette above.
#
# SINGLE SOURCE OF TRUTH for both the static export (plotVolcano) and the
# interactive plot (add_volcano_labels). Deriving the colour twice is how a
# label ends up disagreeing with the point it labels, which is precisely the
# bug this pair of functions exists to prevent -- keep them the only place
# .volcano_cat_colors is indexed.
#
# An NA logFC has no direction and an NA/FALSE significance is not a hit, so
# both fall to "Insignificant" rather than being dropped.
# @noRd
volcano_point_category <- function(significant, logFC) {
  ifelse(
    is.na(significant) | !significant | is.na(logFC),
    "Insignificant",
    ifelse(logFC < 0, "Down-regulated", "Up-regulated")
  )
}

# @noRd
volcano_category_color <- function(category) {
  unname(.volcano_cat_colors[category])
}

# Proteins of interest are drawn as shape 21: gold fill, black outline, so they
# read on top of both the grey cloud and the red/blue significant points.
.volcano_poi_fill    <- "gold"
.volcano_poi_outline <- "black"
# Darkgoldenrod, NOT .volcano_poi_fill: geom_label_repel draws on a white label
# background, and gold text on white is unreadable.
.volcano_poi_label_color <- "#B8860B"

# Build plotly hover `text` for volcano points: always `ID: ...`; optional second
# line from the real gene-symbol metadata column when `gs_vals` is provided
# (same length as ids); optional third line from the user-selected label column
# when `lbl_vals` + `lbl_col_name` are provided and length matches ids.
# @noRd
volcano_build_hover_text <- function(ids,
                                     gs_vals = NULL, gs_col_name = NULL,
                                     lbl_vals = NULL, lbl_col_name = NULL) {
  ids <- as.character(ids)
  ht  <- paste0("ID: ", ids)

  if (!is.null(gs_vals)) {
    gs_vals <- as.character(gs_vals)
    if (length(gs_vals) == length(ids)) {
      nm <- if (!is.null(gs_col_name) && nzchar(as.character(gs_col_name)[1L])) {
        as.character(gs_col_name)[1L]
      } else {
        "geneSymbol"
      }
      ht <- paste0(ht, "<br>", nm, ": ", gs_vals)
    }
  }

  if (!is.null(lbl_vals) && !is.null(lbl_col_name) &&
      nzchar(as.character(lbl_col_name)[1L])) {
    lbl_vals <- as.character(lbl_vals)
    if (length(lbl_vals) == length(ids)) {
      ht <- paste0(ht, "<br>", as.character(lbl_col_name)[1L], ": ", lbl_vals)
    }
  }

  ht
}

# Muffle ONLY ggplot2's "Ignoring unknown aesthetics" warning, letting every
# other warning through untouched.
#
# The interactive volcano passes its hover string as aes(text = ), which is how
# ggplotly(tooltip = "text") is documented to receive custom hover text -- but
# `text` is not a ggplot2 aesthetic, so ggplot2's layer() warns about it by
# design. There is no supported way to register it: a Geom subclass with
# optional_aes = "text" does silence the warning, but plotly's geom2trace
# dispatches on the exact geom class name, so the subclass falls through to
# geom2trace.default and renders an EMPTY trace.
#
# Matching on the message keeps this narrow -- a blanket suppressWarnings()
# around plot construction would also swallow real problems (missing values
# dropped, scale overrides, and so on).
# @noRd
volcano_muffle_unknown_aes <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (grepl("unknown aesthetics", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# Default number of top-significant features labelled on a volcano plot.
# Single source for the fallback used across tab_stat_plot.R's per-contrast
# registry reads and this file's helper defaults.
volcano_default_top_n <- function() 20L

# #Input parameters- 
# ome- ome that plot is run on
# volcano_groups- current group selected in the plot sidebar
# volcano_contrasts- current contrast selected in the plot sidebar
# df- stat_results of selected ome
# sig.col- color of significant points
# bg.col- color of non significant points

plotVolcano <- function(ome, volcano_groups, volcano_contrasts, df, stat_params, stat_results,
                        sig.col = 'darkred', bg.col = 'gray', gene_symbol_col = "geneSymbol",
                        label_proteins = character(0), label_mode = character(0),
                        label_column = "id", label_split_enabled = FALSE,
                        label_split_sep = ";", label_display_trim_enabled = FALSE,
                        n_top = volcano_default_top_n(),
                        interactive = FALSE) {
  
  cat('\n-- plotVolcano --\n')

  if (is.null(stat_params())) stop("stat_params is NULL")
  if (is.null(stat_results())) stop("stat_results is NULL")
  
  ##LOG FC COLUMN##
  if (stat_params()[[ome]]$test == "One-sample Moderated T-test") {
    keyword <- volcano_groups
    logfc_pattern <- paste0("(?i)(?=.*", keyword, ")(?=.*", "logFC.", ")")
  } else if (stat_params()[[ome]]$test == "Two-sample Moderated T-test") {
    groups <- unlist(strsplit(volcano_contrasts, " / "))
    contrast_name <- paste0(groups[1], "_over_", groups[2])
    logfc_pattern <- paste0("logFC.*", contrast_name)
  } 
  
  logFC_col <- grep(logfc_pattern, colnames(df), value = TRUE, perl = TRUE, ignore.case = TRUE)[1]
  
  
  ##LOG P VALUE COLUMN##
  if (stat_params()[[ome]]$test == "One-sample Moderated T-test") {
    keyword <- volcano_groups
    logP_pattern <- paste0("(?i)(?=.*", keyword, ")(?=.*", "Log.P.Value.", ")")
  } else if (stat_params()[[ome]]$test == "Two-sample Moderated T-test") {
    groups <- unlist(strsplit(volcano_contrasts, " / "))
    contrast_name <- paste0(groups[1], "_over_", groups[2])
    logP_pattern  <- paste0("Log\\.P\\.Value.*", contrast_name)
  } 
  
  logP_col <- grep(logP_pattern, colnames(df), value = TRUE, perl = TRUE, ignore.case = TRUE)[1]
  
  
  ##ADJ P VALUE COLUMN##
  if (stat_params()[[ome]]$test == "One-sample Moderated T-test") {
    keyword <- volcano_groups
    adjP_pattern <- paste0("(?i)(?=.*", keyword, ")(?=.*", "adj.P.Val.", ")")
  } else if (stat_params()[[ome]]$test == "Two-sample Moderated T-test") {
    groups <- unlist(strsplit(volcano_contrasts, " / "))
    contrast_name <- paste0(groups[1], "_over_", groups[2])
    adjP_pattern  <- paste0("adj\\.P\\.Val.*", contrast_name)
  } 
  
  adjP_col <- grep(adjP_pattern, colnames(df), value = TRUE, perl = TRUE, ignore.case = TRUE)[1]
  
  ##P VAL COLUMN##
  if (stat_params()[[ome]]$test == "One-sample Moderated T-test") {
    keyword <- volcano_groups
    pval_pattern <- paste0("(?i)(?=.*", keyword, ")(?=.*", "P.value.", ")")
  } else if (stat_params()[[ome]]$test == "Two-sample Moderated T-test") {
    groups <- unlist(strsplit(volcano_contrasts, " / "))
    contrast_name <- paste0(groups[1], "_over_", groups[2])
    pval_pattern  <- paste0("P\\.value.*", contrast_name)
  }

  pval_col <- grep(pval_pattern, colnames(df), value = TRUE, perl = TRUE, ignore.case = TRUE)[1]

  ##ID COLUMN##
  id_col <- grep("id", colnames(df), value = TRUE, perl = TRUE, ignore.case = TRUE)[1]
  
  ##GENE SYMBOL COLUMN##
  #make a parameter so this could be user-specified
  geneSymbol_col <- tryCatch({
    grep(gene_symbol_col, colnames(df), value = TRUE, perl = TRUE, ignore.case = TRUE)[1]
  }, error = function(e) {
    NULL
  })
  
  ## Check columns exist
  required_cols <- c(logFC_col, logP_col, adjP_col, id_col)
  if(!all(required_cols %in% colnames(df))) {
    stop("Some required columns are missing in the result data.")
  }
  
  
  # Only filter out rows where logP is NA (essential for volcano plot)
  # Keep rows with NA in other columns as they might be legitimately untested
  df <- df[!is.na(df[[logP_col]]), ]
  
  ## Add columns for plotting
  df$id <- df[[id_col]]
  df$logFC <- df[[logFC_col]]
  df$adj.P.Val <- as.numeric(df[[adjP_col]])
  df$logP <- df[[logP_col]]
  df$P.Value <- if (!is.na(pval_col)) as.numeric(df[[pval_col]]) else NA_real_
  
  # Resolve the user-selected label column into df$geneSymbol.
  # NOTE: geneSymbol is repurposed as "resolved label text"  -  it may contain
  # values from any rdesc column (not necessarily a literal gene symbol).
  lbl_col <- if (!is.null(label_column) && nzchar(label_column) &&
                   label_column %in% colnames(df)) label_column else "id"
  # Real gene symbol column for hover only (before df$geneSymbol is repurposed for labels)
  gs_for_hover <- if (!is.na(geneSymbol_col) && geneSymbol_col %in% colnames(df)) {
    as.character(df[[geneSymbol_col]])
  } else {
    NULL
  }
  df$geneSymbol <- resolve_volcano_label_text(
    df[[lbl_col]],
    split_enabled = isTRUE(label_split_enabled),
    separator     = label_split_sep
  )
  # Fall back to feature id for any row where the resolved label is NA or empty
  na_mask <- is.na(df$geneSymbol) | !nzchar(df$geneSymbol)
  df$geneSymbol[na_mask] <- df$id[na_mask]
  
  ## Define significance based on chosen stat and cutoff
  sig_cutoff <- stat_params()[[ome]]$cutoff
  sig_stat <- stat_params()[[ome]]$stat
  
  # Always use nominal p-values for Y-axis
  # stat <- df$logP
  
  # Compute threshold for dashed line
  if(sig_stat == "adj.p.val") {
    passing.id <- which(df$adj.P.Val < sig_cutoff)
    if(length(passing.id) > 0){
      # Set y-axis threshold based on maximum nominal p-value among features that pass adj.p filter
      # This corresponds to the logic used in the original ProTIGY volcano plot
      y_cutoff <- -log10(max(df$P.Value[passing.id], na.rm = TRUE))
    } else {
      y_cutoff <- Inf
    }
  } else {
    y_cutoff <- -log10(sig_cutoff)
  }
  
  df$Significant <- df$logP > y_cutoff
  # Category drives the point colour: direction when significant, "Insignificant"
  # otherwise. Derived from $Significant rather than re-deriving the comparison,
  # so a point's colour can never disagree with the cutoff line or the label gate.
  # An NA logFC has no direction, so it stays in the grey cloud rather than being
  # silently dropped by a factor level it does not match.
  df$category    <- volcano_point_category(df$Significant, df$logFC)
  df$point_color <- volcano_category_color(df$category)

  if (stat_params()[[ome]]$test == "Two-sample Moderated T-test"){
    group_contrast<- volcano_contrasts
  } else if (stat_params()[[ome]]$test == "One-sample Moderated T-test") {
    group_contrast<- volcano_groups
  }
  ## Plot
  # Hover: always ID + the real gene-symbol column when present. When the
  # user-selected label column is neither the id column nor the detected
  # geneSymbol column, append a third line with the resolved label value so
  # the tooltip matches the on-plot annotation.
  is_id_col <- identical(tolower(lbl_col), tolower(id_col))
  is_gs_col <- !is.null(geneSymbol_col) && !is.na(geneSymbol_col) &&
               identical(tolower(lbl_col), tolower(geneSymbol_col))

  extra_lbl_vals <- if (!is_id_col && !is_gs_col) df$geneSymbol else NULL
  extra_lbl_name <- if (!is_id_col && !is_gs_col) lbl_col       else NULL

  # `text` is a plotly convention consumed by ggplotly(tooltip = "text"), NOT a
  # ggplot2 aesthetic -- mapping it makes ggplot2's layer() emit "Ignoring
  # unknown aesthetics: text", once per layer. The PDF export never reads it, so
  # it is only attached for the interactive plot; that alone removes the warning
  # from the export path, which builds one plot per contrast.
  #
  # Do NOT "fix" the remaining interactive warning with a Geom subclass carrying
  # optional_aes = "text": it silences the warning, but plotly's geom2trace
  # dispatches on the exact geom class name, so the subclass falls through to
  # geom2trace.default and the trace renders EMPTY. Verified. The interactive
  # call site muffles that one warning by message instead.
  df$.hover_text <- if (interactive) {
    volcano_build_hover_text(
      df$id,
      gs_vals      = gs_for_hover,
      gs_col_name  = geneSymbol_col,
      lbl_vals     = extra_lbl_vals,
      lbl_col_name = extra_lbl_name
    )
  } else {
    NULL
  }

  # Attach the plotly-only aesthetic only when it will actually be read.
  hover_aes <- if (interactive) aes(text = .data$.hover_text) else NULL
  # Title reads "<numerator> over <denominator>" for two-sample contrasts (stored
  # as "<group1> / <group2>"); a one-sample group name is used as-is.
  contrast_title <- if (stat_params()[[ome]]$test == "Two-sample Moderated T-test") {
    paste(unlist(strsplit(group_contrast, " / ", fixed = TRUE)), collapse = " over ")
  } else {
    group_contrast
  }
  # Name the statistic the cutoff is actually applied to. Hardcoding "Adj. P"
  # would mislabel a run where the user picked nominal p in Statistics > Summary.
  cutoff_stat_label <- if (identical(sig_stat, "adj.p.val")) "Adj. P" else "Nom. P"

  # Points are drawn insignificant-first so the grey cloud sits UNDER the
  # significant points -- with ~10k features overplotting is heavy and this
  # order is what keeps the hits visible.
  cat_layer <- function(cat_name) {
    d <- df[!is.na(df$category) & df$category == cat_name, , drop = FALSE]
    if (nrow(d) == 0L) return(NULL)
    geom_point(
      data = d,
      mapping = utils::modifyList(
        aes(x = .data$logFC, y = .data$logP, color = .data$point_color),
        hover_aes %||% list()
      ),
      inherit.aes = FALSE, size = 1, na.rm = TRUE
    )
  }

  volcano <- ggplot(df, utils::modifyList(aes(x = .data$logFC, y = .data$logP),
                                   hover_aes %||% list())) +
    cat_layer("Insignificant") +
    cat_layer("Down-regulated") +
    cat_layer("Up-regulated") +
    scale_color_identity() +
    geom_hline(yintercept = y_cutoff, color = "black", linetype = "dashed", linewidth = 0.5) +
    labs(
      title = paste0("Volcano plot for ", ome, ": ", contrast_title),
      # The cutoff is metadata about the plot, not part of the comparison being
      # plotted, so it sits in the subtitle rather than the title.
      # sig_cutoff is stat_params()[[ome]]$cutoff -- the shared threshold set in
      # Statistics > Summary and used for the colouring and the cutoff line
      # above. Never a literal: the subtitle has to move when the user moves it.
      subtitle = paste0(cutoff_stat_label, " cutoff: ", sig_cutoff),
      x = "log2(fold change)",
      y = "-log10(p-value)"
    ) +
    theme_bw() +
    theme(
      plot.title       = element_text(face = "bold", size = 14, hjust = 0.5),
      # hjust = 0.5 to sit under the centred title: theme_bw() left-aligns the
      # subtitle by default, which reads as a misalignment rather than a choice.
      plot.subtitle    = element_text(face = "plain", size = 12,
                                      colour = "black", hjust = 0.5),
      axis.title.x     = element_text(face = "bold", size = 12),
      axis.title.y     = element_text(face = "bold", size = 12),
      axis.text        = element_text(size = 8),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank()
    )

  # Highlight and label are independent, mirroring add_volcano_labels():
  #   * HIGHLIGHT (gold geom_point)  -  POI-exclusive; drawn whenever
  #     label_proteins are supplied, regardless of label_mode.
  #   * LABEL (ggrepel label)        -  driven only by label_mode.

  ## HIGHLIGHT PASS  -  gold markers for POI points, independent of label_mode.
  # shape 21 reads `fill`, not `colour`, so the gold fill is a fixed layer
  # parameter and cannot collide with the scale_color_identity() the category
  # layers use. `colour` here is the outline ring only.
  if (length(label_proteins) > 0) {
    poi_hl <- df[df$id %in% label_proteins, , drop = FALSE]
    if (nrow(poi_hl) > 0) {
      poi_hl$label_col <- .volcano_poi_fill
      volcano <- volcano +
        geom_point(
          data        = poi_hl,
          mapping = utils::modifyList(
            aes(x = .data$logFC, y = .data$logP),
            hover_aes %||% list()
          ),
          inherit.aes = FALSE,
          shape       = 21,
          # Larger than the size-1 category points on purpose: at size 1 the
          # black outline ring swallows the gold fill and the POI disappears.
          size        = 1.5,
          fill        = .volcano_poi_fill,
          color       = .volcano_poi_outline,
          stroke      = 0.3,
          na.rm       = TRUE,
          show.legend = FALSE
        )
    }
  }

  ## LABEL PASS  -  ggrepel text annotations, driven by label_mode only.
  if (length(label_mode) > 0) {
    label_df_gg <- data.frame(
      id = character(0), logFC = numeric(0), logP = numeric(0),
      label_txt = character(0), label_col = character(0),
      stringsAsFactors = FALSE
    )

    if ("significant" %in% label_mode) {
      sig_rows <- volcano_select_significant(df, label_mode, n_top, top = FALSE)
    } else if ("significant_top20" %in% label_mode) {
      sig_rows <- volcano_select_significant(df, label_mode, n_top, top = TRUE)
    } else {
      sig_rows <- df[FALSE, , drop = FALSE]
    }
    if (nrow(sig_rows) > 0) {
      label_df_gg <- rbind(label_df_gg, data.frame(
        id = sig_rows$id, logFC = sig_rows$logFC, logP = sig_rows$logP,
          label_txt = sig_rows$geneSymbol, label_col = sig_rows$point_color,
        stringsAsFactors = FALSE
      ))
    }

    if ("poi" %in% label_mode && length(label_proteins) > 0) {
      poi_rows <- df[df$id %in% label_proteins, ]
      if (nrow(poi_rows) > 0) {
        label_df_gg <- label_df_gg[!label_df_gg$id %in% poi_rows$id, ]
        label_df_gg <- rbind(label_df_gg, data.frame(
          id = poi_rows$id, logFC = poi_rows$logFC, logP = poi_rows$logP,
          label_txt = poi_rows$geneSymbol,
          label_col = .volcano_poi_label_color,
          stringsAsFactors = FALSE
        ))
      }
    }

    if (nrow(label_df_gg) > 0) {
      label_df_gg$label_txt <- volcano_maybe_display_trim(
        label_df_gg$label_txt, label_display_trim_enabled
      )
      if (interactive) {
        label_df_gg$.hover_text <-
          df$.hover_text[match(as.character(label_df_gg$id), as.character(df$id))]
      }
      # geom_label_repel, not geom_text_repel: the white label box is what keeps
      # a red/blue label readable over the point cloud it sits in (bg.color/bg.r
      # were the text_repel equivalent and have no meaning here -- fill,
      # label.padding, label.r and label.size own that job now).
      # `color` stays an aes mapped through scale_color_identity(), so each label
      # takes the colour of the point it labels.
      # max.overlaps = Inf: draw every requested label rather than silently
      # discarding the ones that do not fit. With "label all significant" on a
      # large ome this is a lot of labels by construction -- that is the mode
      # doing what it says, not a layout failure.
      volcano <- volcano +
        ggrepel::geom_label_repel(
          data          = label_df_gg,
          aes(x = .data$logFC, y = .data$logP, label = .data$label_txt,
              color = .data$label_col),
          inherit.aes   = FALSE,
          fill          = "white",
          size          = 3,
          # Plain, not bold. The reference script this call's parameters came
          # from bolds its labels because they are 1.7 mm on a small figure and
          # need the weight to stay legible; at 3 mm here bold just thickens a
          # crowded field. The group annotations are the only bold text on the
          # plot besides the title.
          fontface      = "plain",
          box.padding   = 0.1,
          point.padding = 0,
          label.padding = 0.1,
          label.r       = 0.1,
          label.size    = 0.15,
          segment.color = "black",
          segment.size  = 0.3,
          max.overlaps  = Inf,
          min.segment.length = 0,
          force         = 20,
          seed          = 42,
          show.legend   = FALSE
        )
    }
  }

  return(volcano)

}


################################################################################
# Feature search and volcano labeling helpers
################################################################################

# Escape all PCRE metacharacters so the string can be used as a literal
# pattern inside grep/grepl/sub/gsub with perl = TRUE.
# Note: \\ matches literal backslash; \] matches literal ] without closing the class.
regex_escape <- function(s) {
  gsub(r"(([.\\|()[\]{}^$*+?#]))", "\\\\\\1", s, perl = TRUE)
}

# Resolve the stat-result column names needed for a given test/group/contrast.
# Returns a named list: logfc_col, logp_col, adjp_col, pval_col, id_col, gs_col
# df: stat_results()[[ome]]
# test: one of "One-sample Moderated T-test" / "Two-sample Moderated T-test"
# volcano_groups: group name for one-sample test (or NULL)
# volcano_contrasts: contrast string "A / B" for two-sample test (or NULL)
get_volcano_cols <- function(df, test, volcano_groups, volcano_contrasts) {
  if (test == "One-sample Moderated T-test") {
    keyword    <- regex_escape(volcano_groups)
    logfc_col  <- grep(paste0("(?i)(?=.*", keyword, ")(?=.*logFC\\.)"),       colnames(df), value = TRUE, perl = TRUE)[1]
    logp_col   <- grep(paste0("(?i)(?=.*", keyword, ")(?=.*Log\\.P\\.Value\\.)"), colnames(df), value = TRUE, perl = TRUE)[1]
    adjp_col   <- grep(paste0("(?i)(?=.*", keyword, ")(?=.*adj\\.P\\.Val\\.)"),   colnames(df), value = TRUE, perl = TRUE)[1]
    pval_col   <- grep(paste0("(?i)(?=.*", keyword, ")(?=.*(?<!Log\\.)P\\.value\\.)"), colnames(df), value = TRUE, perl = TRUE)[1]
  } else {
    groups        <- unlist(strsplit(as.character(volcano_contrasts), " / "))
    contrast_name <- regex_escape(paste0(groups[1], "_over_", groups[2]))
    logfc_col  <- grep(paste0("logFC.*", contrast_name),          colnames(df), value = TRUE, perl = TRUE, ignore.case = TRUE)[1]
    logp_col   <- grep(paste0("Log\\.P\\.Value.*", contrast_name), colnames(df), value = TRUE, perl = TRUE, ignore.case = TRUE)[1]
    adjp_col   <- grep(paste0("adj\\.P\\.Val.*", contrast_name),   colnames(df), value = TRUE, perl = TRUE, ignore.case = TRUE)[1]
    pval_col   <- grep(paste0("(?<!Log\\.)P\\.value.*", contrast_name), colnames(df), value = TRUE, perl = TRUE, ignore.case = TRUE)[1]
  }

  id_col <- grep("^id$", colnames(df), value = TRUE, ignore.case = TRUE)[1]
  gs_col <- tryCatch(
    grep("geneSymbol", colnames(df), value = TRUE, ignore.case = TRUE)[1],
    error = function(e) NA_character_
  )

  list(logfc = logfc_col, logp = logp_col, adjp = adjp_col,
       pval = pval_col, id = id_col, gs = gs_col)
}


# Build the standardized plotting data frame from raw stat_results for a given
# test/group/contrast. Returns df with columns: id, logFC, logP, adj.P.Val,
# P.Value, geneSymbol, Significant.
build_volcano_df <- function(df_raw, cols, sig_cutoff, sig_stat) {
  # Validate required columns exist
  required <- c(cols$logfc, cols$logp, cols$adjp, cols$pval, cols$id)
  missing  <- required[is.na(required) | !required %in% colnames(df_raw)]
  if (length(missing) > 0) {
    stop("Missing required volcano columns: ", paste(missing, collapse = ", "))
  }

  df <- df_raw[!is.na(df_raw[[cols$logp]]), ]
  df$id        <- as.character(df[[cols$id]])
  df$logFC     <- df[[cols$logfc]]
  df$logP      <- df[[cols$logp]]
  df$adj.P.Val <- as.numeric(df[[cols$adjp]])
  df$P.Value   <- as.numeric(df[[cols$pval]])
  df$geneSymbol <- if (!is.na(cols$gs) && cols$gs %in% colnames(df_raw)) df_raw[!is.na(df_raw[[cols$logp]]), cols$gs] else df$id

  # Compute significance threshold
  if (sig_stat == "adj.p.val") {
    passing_id <- which(df$adj.P.Val < sig_cutoff)
    y_cutoff <- if (length(passing_id) > 0) -log10(max(df$P.Value[passing_id], na.rm = TRUE)) else Inf
  } else {
    y_cutoff <- -log10(sig_cutoff)
  }
  df$Significant <- df$logP > y_cutoff

  attr(df, "y_cutoff") <- y_cutoff
  df
}

# Returns the feature ID closest to a plotly click event point.
# click: list with $x (logFC) and $y (logP) from event_data("plotly_click")
# df: data frame with columns logFC, logP, id
# tol: maximum Euclidean distance threshold (in data coordinates) to match
get_clicked_feature_id <- function(click, df, tol = 0.01) {
  if (nrow(df) == 0 || is.null(click$x) || is.null(click$y)) {
    return(NA_character_)
  }

  dx   <- abs(df$logFC - click$x)
  dy   <- abs(df$logP  - click$y)
  dist <- sqrt(dx^2 + dy^2)

  idx <- which.min(dist)

  # Reject if beyond tolerance (Euclidean distance threshold = tol * sqrt(2))
  if (dist[idx] > tol * sqrt(2)) {
    return(NA_character_)
  }

  as.character(df$id[idx])
}


# Resolve on-plot label text from a raw metadata column vector.
# For each element: if split_enabled is FALSE (or separator is empty), return
# as-is (coerced to character). If split_enabled is TRUE, split on separator
# (literal), trim whitespace, drop NA / empty / whitespace-only tokens, and
# return the first surviving token (NA_character_ if none survive).
# Returns a character vector of the same length as `values`.
resolve_volcano_label_text <- function(values, split_enabled = FALSE, separator = ";") {
  values <- as.character(values)
  if (!isTRUE(split_enabled) || is.null(separator) || !nzchar(separator)) {
    return(values)
  }
  vapply(values, function(v) {
    if (is.na(v)) return(NA_character_)
    tokens <- strsplit(v, separator, fixed = TRUE)[[1]]
    tokens <- trimws(tokens)
    tokens <- tokens[!is.na(tokens) & nzchar(tokens)]
    if (length(tokens) == 0L) NA_character_ else tokens[[1L]]
  }, character(1L), USE.NAMES = FALSE)
}

# Shorten volcano plot / hover / sidebar display strings: `ProteinID_siteID_*`
# -> `ProteinID_siteID` using `protigy_legacy_protein_site_display_id()` (same
# ID detection as gene-symbol conversion), then cap length with an ellipsis.
# @noRd
volcano_display_trim <- function(x, max_chars = 56L) {
  x <- as.character(x)
  if (length(x) == 0L) return(x)
  mc <- as.integer(max_chars)[1L]
  if (is.na(mc) || mc < 12L) mc <- 56L

  s2 <- protigy_legacy_protein_site_display_id(x)
  for (i in seq_along(x)) {
    if (is.na(s2[i])) {
      x[i] <- NA_character_
      next
    }
    s <- s2[i]
    if (!nzchar(s)) {
      x[i] <- s
      next
    }
    if (nchar(s) > mc) {
      s <- paste0(substr(s, 1L, mc - 1L), "\u2026")
    }
    x[i] <- s
  }
  x
}

# Apply `volcano_display_trim()` when `trim_enabled` is TRUE; otherwise pass-through.
# @noRd
volcano_maybe_display_trim <- function(x, trim_enabled) {
  if (isTRUE(trim_enabled)) volcano_display_trim(x) else as.character(x)
}

# Tokenize a raw search string into a character vector of feature IDs.
# Accepts space (including newlines/tabs), comma, and semicolon as delimiters.
# Drops empty tokens.
parse_protein_search_input <- function(raw) {
  if (is.null(raw) || nchar(trimws(raw)) == 0) {
    return(character(0))
  }
  tokens <- unlist(strsplit(raw, "[,;\\s]+", perl = TRUE))
  tokens <- trimws(tokens)
  tokens[nchar(tokens) > 0]
}

# Direction settings travel inside label_mode as extra tokens:
#   "label_up" / "label_down"   direction is ticked
#   "label_dir_none"            neither direction ticked (label nothing)
#   "n_up:N" / "n_down:N"       how many top features per direction
# No direction tokens at all (older callers, tests) = both directions.
# @noRd
volcano_dir_flags <- function(label_mode) {
  if ("label_dir_none" %in% label_mode) return(c(up = FALSE, down = FALSE))
  up   <- "label_up"   %in% label_mode
  down <- "label_down" %in% label_mode
  if (!up && !down) return(c(up = TRUE, down = TRUE))
  c(up = up, down = down)
}

# Per-direction top-N from the n_up:/n_down: tokens; falls back to n_top.
# @noRd
volcano_dir_counts <- function(label_mode, n_top = volcano_default_top_n()) {
  get_n <- function(prefix) {
    m <- grep(paste0("^", prefix, ":"), label_mode, value = TRUE)
    n <- if (length(m)) suppressWarnings(as.integer(sub("^[^:]*:", "", m[1]))) else NA_integer_
    if (is.na(n)) as.integer(n_top)[1L] else n
  }
  c(up = get_n("n_up"), down = get_n("n_down"))
}

# Significant features to label, honouring the up/down choices.
# top = TRUE : top N up-regulated and/or top N down-regulated (N per direction)
# top = FALSE: all significant in the ticked direction(s)
# @noRd
volcano_select_significant <- function(df, label_mode, n_top = volcano_default_top_n(),
                                       top = TRUE) {
  sig <- df[!is.na(df$Significant) & df$Significant == TRUE, , drop = FALSE]
  flags <- volcano_dir_flags(label_mode)
  cnt   <- volcano_dir_counts(label_mode, n_top)
  pick <- function(rows, keep, n) {
    if (!keep) return(rows[FALSE, , drop = FALSE])
    if (top) volcano_label_top_significant_subset(rows, n) else rows
  }
  up <- sig[!is.na(sig$logFC) & sig$logFC > 0, , drop = FALSE]
  dn <- sig[!is.na(sig$logFC) & sig$logFC < 0, , drop = FALSE]
  rbind(pick(up, flags[["up"]], cnt[["up"]]),
        pick(dn, flags[["down"]], cnt[["down"]]))
}

# Among Significant rows with non-NA logP, keep up to n: sort by decreasing logP,
# then decreasing abs(logFC). Ties on (logP, abs(logFC)): keep all matching rows
# at the cutoff (may exceed n).
# @noRd
volcano_label_top_significant_subset <- function(df, n = volcano_default_top_n()) {
  n <- as.integer(n)[1L]
  if (is.na(n) || n < 1L || nrow(df) == 0L) {
    return(df[FALSE, , drop = FALSE])
  }
  sig <- df[!is.na(df$Significant) & df$Significant == TRUE, , drop = FALSE]
  if (nrow(sig) == 0L) {
    return(sig)
  }
  sig <- sig[!is.na(sig$logP), , drop = FALSE]
  if (nrow(sig) == 0L) {
    return(sig)
  }
  ord <- order(sig$logP, abs(sig$logFC), decreasing = c(TRUE, TRUE), na.last = TRUE)
  sig <- sig[ord, , drop = FALSE]
  abs_fc <- abs(sig$logFC)
  if (nrow(sig) <= n) {
    return(sig)
  }
  p_n <- sig$logP[n]
  abs_n <- abs_fc[n]
  lp <- sig$logP
  lf <- sig$logFC
  abs_lf <- abs(lf)
  take <- if (is.na(abs_n)) {
    lp > p_n | (lp == p_n & is.na(lf))
  } else {
    lp > p_n | (lp == p_n & !is.na(abs_lf) & abs_lf >= abs_n)
  }
  sig[take, , drop = FALSE]
}

#' Feature IDs that receive volcano labels for one group/contrast (mirrors `add_volcano_labels`).
#'
#' @param df_plot Output of `build_volcano_df()` (columns include `id`, `Significant`, ...).
#' @param label_mode Character vector; may include `"poi"`, `"significant_top20"`, `"significant"`.
#' @param poi Character vector of manually selected POI feature IDs.
#' @param n_top Integer; how many top significant features to label when `"significant_top20"` is active. Defaults to `volcano_default_top_n()`.
#' @return `character()` of unique feature IDs (empty if nothing would be labeled).
#' @noRd
volcano_labeled_feature_ids <- function(df_plot, label_mode, poi, n_top = volcano_default_top_n()) {
  if (is.null(label_mode) || length(label_mode) == 0) {
    label_mode <- character(0)
  }
  poi <- unique(as.character(poi))
  show_poi <- "poi" %in% label_mode
  show_sig <- "significant" %in% label_mode
  show_sig_top <- "significant_top20" %in% label_mode

  if (!show_poi && !show_sig && !show_sig_top) {
    return(character(0))
  }

  sig_ids <- character(0)
  if (show_sig) {
    sig_rows <- volcano_select_significant(df_plot, label_mode, n_top, top = FALSE)
    sig_ids <- as.character(sig_rows$id)
  } else if (show_sig_top) {
    sig_rows <- volcano_select_significant(df_plot, label_mode, n_top, top = TRUE)
    sig_ids <- as.character(sig_rows$id)
  }

  poi_ids <- character(0)
  if (show_poi && length(poi) > 0) {
    poi_ids <- as.character(df_plot$id[as.character(df_plot$id) %in% poi])
  }

  unique(c(sig_ids, poi_ids))
}


#' Compute the union of labeled feature IDs across all contrasts/groups for one ome.
#'
#' For each group (one-sample) or contrast (two-sample) defined in \code{stat_params_ome},
#' calls \code{volcano_labeled_feature_ids()} and returns the union of all results.
#' Used by the "label across contrasts" feature to build a consistent label set.
#'
#' @param stat_results_ome Data frame; \code{stat_results()[[ome]]}.
#' @param stat_params_ome  Named list; \code{stat_params()[[ome]]}.
#' @param label_mode Character vector; active label modes (e.g. \code{"poi"}, \code{"significant_top20"}).
#' @param poi Character vector of manually selected feature IDs.
#' @param n_top Integer; how many top significant features to label when `"significant_top20"` is active. Defaults to `volcano_default_top_n()`.
#' @return \code{character()} of unique feature IDs (empty if nothing would be labeled).
#' @noRd
volcano_label_union_for_ome <- function(stat_results_ome, stat_params_ome, label_mode, poi, n_top = volcano_default_top_n()) {
  if (is.null(stat_results_ome) || nrow(stat_results_ome) == 0) return(character(0))
  if (is.null(stat_params_ome)) return(character(0))

  test       <- stat_params_ome$test
  sig_cutoff <- stat_params_ome$cutoff
  sig_stat   <- stat_params_ome$stat

  if (is.null(test) || test == "None" || test == "Moderated F test") return(character(0))

  all_ids <- character(0)

  if (test == "One-sample Moderated T-test") {
    groups <- stat_params_ome$groups
    for (group in groups) {
      cols <- tryCatch(
        get_volcano_cols(stat_results_ome, test, group, NULL),
        error = function(e) NULL
      )
      if (is.null(cols)) next
      df_plot <- tryCatch(
        build_volcano_df(stat_results_ome, cols, sig_cutoff, sig_stat),
        error = function(e) NULL
      )
      if (is.null(df_plot)) next
      all_ids <- union(all_ids, volcano_labeled_feature_ids(df_plot, label_mode, poi, n_top))
    }
  } else if (test == "Two-sample Moderated T-test") {
    contrasts <- stat_params_ome$contrasts
    for (contrast in contrasts) {
      cols <- tryCatch(
        get_volcano_cols(stat_results_ome, test, NULL, contrast),
        error = function(e) NULL
      )
      if (is.null(cols)) next
      df_plot <- tryCatch(
        build_volcano_df(stat_results_ome, cols, sig_cutoff, sig_stat),
        error = function(e) NULL
      )
      if (is.null(df_plot)) next
      all_ids <- union(all_ids, volcano_labeled_feature_ids(df_plot, label_mode, poi, n_top))
    }
  }

  all_ids
}


# Add the volcano highlight overlay and color-coded feature labels.
#
# Highlighting (magenta point overlay) and labeling (text annotations) are two
# INDEPENDENT concerns:
#   * Highlight  -  driven ONLY by `poi` (search / click selections). POI points
#     always get the gold marker overlay, regardless of `label_mode`. This is
#     POI-exclusive: significant / top-N points are NOT highlighted gold.
#   * Label      -  driven ONLY by `label_mode`. Text annotations are drawn for
#     whichever modes are active ("poi", "significant", "significant_top20").
#
# p               - plotly object (output of ggplotly)
# df              - data frame with columns: id, logFC, logP, Significant, geneSymbol
# poi             - character vector of feature IDs to highlight (and label when
#                   "poi" is in label_mode)
# label_mode      - character vector; "poi", "significant_top20", and/or "significant"
#                 ("significant" includes all sig; if both sig modes are set, all wins)
# y_cutoff        - significance y threshold (used to identify Significant points)
# hidden_count_rv - reactiveVal or mock_rv; updated with count of hidden labels
# min_dist        - minimum normalized distance between labels (0 to 1 scale)
add_volcano_labels <- function(p, df, poi, label_mode, y_cutoff,
                                hidden_count_rv, min_dist = 0.04,
                                label_display_trim_enabled = FALSE,
                                n_top = volcano_default_top_n()) {

  poi <- unique(as.character(poi))

  show_poi <- "poi" %in% label_mode
  show_sig <- "significant" %in% label_mode
  show_sig_top <- "significant_top20" %in% label_mode

  ## HIGHLIGHT PASS  ----------------------------------------------------------
  # Draw the gold marker overlay for every POI point, independent of any
  # label mode. This is what "search to highlight" produces on its own.
  # Gold fill on a black outline, matching the shape-21 POI marker plotVolcano
  # draws in the export -- the same feature must not change colour between the
  # screen and the PDF. Size stays 9: that is the on-screen hit target, not a
  # colour decision.
  poi_rows_all <- df[as.character(df$id) %in% poi, , drop = FALSE]
  if (nrow(poi_rows_all) > 0) {
    p <- plotly::add_trace(
      p,
      data       = poi_rows_all,
      x          = ~logFC,
      y          = ~logP,
      type       = "scatter",
      mode       = "markers",
      marker     = list(color = .volcano_poi_fill, size = 9,
                        line = list(color = .volcano_poi_outline, width = 1.5)),
      showlegend = FALSE,
      hoverinfo  = "skip",
      inherit    = FALSE
    )
  }

  # Nothing to label if no label mode is active: highlight (above) may still have
  # been applied, but no text annotations are drawn.
  if (!show_poi && !show_sig && !show_sig_top) {
    hidden_count_rv(0L)
    return(p)
  }

  ## LABEL PASS  --------------------------------------------------------------
  # Build the set of features that receive text annotations, driven by label_mode.
  label_df <- data.frame(
    id        = character(0),
    logFC     = numeric(0),
    logP      = numeric(0),
    label_col = character(0),
    label_txt = character(0),
    stringsAsFactors = FALSE
  )

  if (show_sig) {
    sig_rows <- volcano_select_significant(df, label_mode, n_top, top = FALSE)
  } else if (show_sig_top) {
    sig_rows <- volcano_select_significant(df, label_mode, n_top, top = TRUE)
  } else {
    sig_rows <- df[FALSE, , drop = FALSE]
  }
  if (nrow(sig_rows) > 0) {
    label_df <- rbind(label_df, data.frame(
      id        = sig_rows$id,
      logFC     = sig_rows$logFC,
      logP      = sig_rows$logP,
      # Each label takes the colour of the point it labels, same rule as the
      # export. Every row here cleared the cutoff, so in practice this is red
      # for up-regulated and blue for down-regulated.
      label_col = volcano_category_color(
        volcano_point_category(sig_rows$Significant, sig_rows$logFC)
      ),
      label_txt = if (!is.null(sig_rows$geneSymbol)) sig_rows$geneSymbol else sig_rows$id,
      stringsAsFactors = FALSE
    ))
  }

  if (show_poi && length(poi) > 0) {
    poi_rows <- df[df$id %in% poi, ]
    if (nrow(poi_rows) > 0) {
      # POI takes priority  -  remove any existing sig entries for the same IDs
      label_df <- label_df[!label_df$id %in% poi_rows$id, ]
      label_df <- rbind(label_df, data.frame(
        id        = poi_rows$id,
        logFC     = poi_rows$logFC,
        logP      = poi_rows$logP,
        # Darkgoldenrod, NOT the marker's gold: these annotations are drawn on
        # an rgba(255,255,255,0.85) background (see below), where gold text is
        # unreadable. Same reasoning, and same colour, as the export.
        label_col = .volcano_poi_label_color,
        label_txt = if (!is.null(poi_rows$geneSymbol)) poi_rows$geneSymbol else poi_rows$id,
        stringsAsFactors = FALSE
      ))
    }
  }

  if (nrow(label_df) == 0) {
    hidden_count_rv(0L)
    return(p)
  }

  label_df$label_txt <- volcano_maybe_display_trim(
    label_df$label_txt, label_display_trim_enabled
  )

  # Placement order: features of interest first (user explicitly chose them), then
  # by significance. Tie-breaker keeps rows stable. Delimiter-splitting only affects
  # label text, not (logFC, logP) positions  -  it does not change overlap among points.
  poi <- unique(as.character(poi))
  is_poi_row <- label_df$id %in% poi
  ord <- order(!is_poi_row, -label_df$logP, label_df$id)
  label_df <- label_df[ord, , drop = FALSE]

  # Normalize coordinates for overlap detection
  x_range <- range(df$logFC, na.rm = TRUE)
  y_range <- range(df$logP,  na.rm = TRUE)
  x_span  <- diff(x_range)
  y_span  <- diff(y_range)
  if (x_span == 0) x_span <- 1
  if (y_span == 0) y_span <- 1

  placed   <- list()
  hidden   <- 0L
  keep_idx <- integer(0)

  for (i in seq_len(nrow(label_df))) {
    nx <- (label_df$logFC[i] - x_range[1]) / x_span
    ny <- (label_df$logP[i]  - y_range[1]) / y_span

    too_close <- FALSE
    for (pl in placed) {
      if (sqrt((nx - pl$nx)^2 + (ny - pl$ny)^2) < min_dist) {
        too_close <- TRUE
        break
      }
    }

    if (too_close) {
      hidden <- hidden + 1L
    } else {
      placed   <- c(placed, list(list(nx = nx, ny = ny)))
      keep_idx <- c(keep_idx, i)
    }
  }

  hidden_count_rv(hidden)

  label_df_kept <- label_df[keep_idx, , drop = FALSE]
  if (nrow(label_df_kept) == 0) return(p)

  # No marker overlay here: the gold point highlight is POI-exclusive and is
  # drawn in the highlight pass above. The label pass adds text annotations only,
  # so significant / top-N labeled points keep their normal significance color.

  # White-background text annotations (no arrow)
  annotations <- lapply(seq_len(nrow(label_df_kept)), function(i) {
    list(
      x           = label_df_kept$logFC[i],
      y           = label_df_kept$logP[i],
      text        = label_df_kept$label_txt[i],
      font        = list(color = label_df_kept$label_col[i], size = 11,
                         family = "Arial"),
      showarrow   = FALSE,
      xanchor     = "left",
      yanchor     = "bottom",
      xshift      = 6,
      yshift      = 4,
      bgcolor     = "rgba(255,255,255,0.85)",
      bordercolor = label_df_kept$label_col[i],
      borderwidth = 1,
      borderpad   = 2
    )
  })

  # HEADROOM FOR THE TOP LABELS. Annotations are anchored ABOVE their point
  # (yanchor "bottom", yshift 4), so the label belonging to the highest feature
  # is drawn outside the data range -- and plotly's autorange is computed from
  # the data alone, so that label gets clipped against the top panel edge.
  # Extend only the upper bound, and only here, where labels actually exist: a
  # plot with no labels needs no headroom and should keep its natural range.
  # autorange must be switched off explicitly, otherwise it wins over `range`.
  y_min <- min(df$logP, na.rm = TRUE)
  y_max <- max(df$logP, na.rm = TRUE)
  y_span <- y_max - y_min
  if (!is.finite(y_span) || y_span <= 0) y_span <- 1
  p <- plotly::layout(
    p,
    yaxis = list(
      autorange = FALSE,
      range     = c(y_min - 0.05 * y_span, y_max + 0.18 * y_span)
    )
  )

  plotly::layout(p, annotations = annotations)
}
