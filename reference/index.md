# Package index

## Core dplyr Verbs

These functions are supported and have implementations for
PlySummarizedExperiment

- [`mutate(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/mutate.md)
  : Mutate a PlySummarizedExperiment object
- [`filter(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/filter.md)
  : filter PlySummarizedExperiment
- [`arrange(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/arrange.md)
  : arrange rows or columns of PlySummarizedExperiment
- [`slice(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/slice.md)
  : Slice a PlySummarizedExperiment
- [`group_by(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/group_by.md)
  [`ungroup(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/group_by.md)
  : apply groups to PlySummarizedExperiment
- [`summarize(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/summarize.md)
  [`summarise(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/summarize.md)
  : Summarize PlySummarizedExperiment
- [`pull(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/pull.md)
  : extract data from object
- [`select(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/select.md)
  : select assays, rowData, and colData names
- [`slice_max(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)
  [`slice_min(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)
  [`slice_head(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)
  [`slice_tail(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)
  [`slice_sample(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)
  : Extra slice functions for a PlySummarizedExperiment

## Grouping Helpers

Inspect or split grouped PlySummarizedExperiment objects

- [`group_data(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/group_data.md)
  : get grouping data
- [`group_vars(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/group_vars.md)
  : get PlySummarizedExperiment grouping Variables
- [`group_split(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/group_split.md)
  : Split a PlySummarizedExperiment based on groups

## Working with plyxp

Create or work with PlySummarizedExperiment objects

- [`new_plyxp()`](https://jtlandis.github.io/plyxp/reference/new_plyxp.md)
  [`PlySummarizedExperiment()`](https://jtlandis.github.io/plyxp/reference/new_plyxp.md)
  : SummarizedExperiment Shell Object
- [`plyxp()`](https://jtlandis.github.io/plyxp/reference/plyxp.md)
  [`plyxp_on()`](https://jtlandis.github.io/plyxp/reference/plyxp.md) :
  Modify SummarizedExperiment Object
- [`se()`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `se<-`() ``](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`assays(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `assays<-`( ``*`<PlySummarizedExperiment>`*`,`*`<list>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `assays<-`( ``*`<PlySummarizedExperiment>`*`,`*`<SimpleList>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`assay(`*`<PlySummarizedExperiment>`*`,`*`<missing>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`assay(`*`<PlySummarizedExperiment>`*`,`*`<numeric>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`assay(`*`<PlySummarizedExperiment>`*`,`*`<character>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `assay<-`( ``*`<PlySummarizedExperiment>`*`,`*`<missing>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `assay<-`( ``*`<PlySummarizedExperiment>`*`,`*`<numeric>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `assay<-`( ``*`<PlySummarizedExperiment>`*`,`*`<character>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`rowData(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `rowData<-`( ``*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`colData(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `colData<-`( ``*`<PlySummarizedExperiment>`*`,`*`<DataFrame>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `colData<-`( ``*`<PlySummarizedExperiment>`*`,`*`<NULL>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`metadata(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `metadata<-`( ``*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`rownames(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`colnames(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`nrow(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`ncol(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`dimnames(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `dimnames<-`( ``*`<PlySummarizedExperiment>`*`,`*`<list>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`` `dimnames<-`( ``*`<PlySummarizedExperiment>`*`,`*`<NULL>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  [`names(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
  : PlySummarizedExperiment Methods
- [`as.data.frame(`*`<PlySummarizedExperiment>`*`)`](https://jtlandis.github.io/plyxp/reference/as.data.frame.md)
  : create data.frame

## Printing

Control how PlySummarizedExperiment objects and S4 columns are printed

- [`vec_phantom()`](https://jtlandis.github.io/plyxp/reference/plyxp-printing.md)
  [`plyxp_pillar_format()`](https://jtlandis.github.io/plyxp/reference/plyxp-printing.md)
  [`show_tidy()`](https://jtlandis.github.io/plyxp/reference/plyxp-printing.md)
  [`use_show_tidy()`](https://jtlandis.github.io/plyxp/reference/plyxp-printing.md)
  [`use_show_default()`](https://jtlandis.github.io/plyxp/reference/plyxp-printing.md)
  : Printing within tibble with S4 objects

## Data

- [`se_simple`](https://jtlandis.github.io/plyxp/reference/se_simple.md)
  : Plyxp Simple Example Summarized Experiment

## Contextual Functions

Syntax used to evaluate an expression in a different context of the mask

- [`cols()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
  [`rows()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
  [`col_ctx()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
  [`row_ctx()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
  [`assay_ctx()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
  : plyxp contexts

## Contextual Pronouns

Pronouns available within dplyr verbs when using a
PlySummarizedExperiment. These are exported for R CMD CHECK.

- [`.assays`](https://jtlandis.github.io/plyxp/reference/dot-pronouns.md)
  [`.assays_asis`](https://jtlandis.github.io/plyxp/reference/dot-pronouns.md)
  [`.rows`](https://jtlandis.github.io/plyxp/reference/dot-pronouns.md)
  [`.rows_asis`](https://jtlandis.github.io/plyxp/reference/dot-pronouns.md)
  [`.cols`](https://jtlandis.github.io/plyxp/reference/dot-pronouns.md)
  [`.cols_asis`](https://jtlandis.github.io/plyxp/reference/dot-pronouns.md)
  : contextual plyxp pronouns

## vctrs Support

To have a common interface for working with S3 and S4 objects, plyxp
masks several key vctrs functions as S7 generics.

- [`vec_size()`](https://jtlandis.github.io/plyxp/reference/vctrs-vec_size.md)
  : extract the size of a vector
- [`vec_slice()`](https://jtlandis.github.io/plyxp/reference/vctrs_slice.md)
  : Get observations of a vector
- [`vec_rep()`](https://jtlandis.github.io/plyxp/reference/vctrs-vec_rep.md)
  [`vec_rep_each()`](https://jtlandis.github.io/plyxp/reference/vctrs-vec_rep.md)
  : replicate a vector
- [`vec_recycle()`](https://jtlandis.github.io/plyxp/reference/vctrs-vec_recycle.md)
  : Recycle a vector
- [`vec_chop()`](https://jtlandis.github.io/plyxp/reference/vctrs-vec_chop.md)
  : chop a vector
- [`list_unchop()`](https://jtlandis.github.io/plyxp/reference/list_unchop.md)
  : unchop a list of objects
- [`vec_group_id()`](https://jtlandis.github.io/plyxp/reference/vec_group_id.md)
  [`vec_group_loc()`](https://jtlandis.github.io/plyxp/reference/vec_group_id.md)
  : Create Group Indices
- [`vec_ptype2()`](https://jtlandis.github.io/plyxp/reference/vec_ptype2.md)
  : Create a common prototype of two vectors
- [`vec_ptype_common()`](https://jtlandis.github.io/plyxp/reference/vec_ptype_common.md)
  : find the common ptype
- [`class_vctrs`](https://jtlandis.github.io/plyxp/reference/vectors.md)
  [`class_s4_vctrs`](https://jtlandis.github.io/plyxp/reference/vectors.md)
  [`class_DF`](https://jtlandis.github.io/plyxp/reference/vectors.md)
  [`class_CompressedList`](https://jtlandis.github.io/plyxp/reference/vectors.md)
  : S7 classes for vctrs and S4 Vectors
