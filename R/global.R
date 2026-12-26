# Set the initial number of sessions using a plain environment rather than
# shiny::reactiveValues() so srcref metadata is not captured at build time
# when R_KEEP_PKG_SOURCE=yes during staged installation.
users <- new.env(parent = emptyenv())
users$count <- 0
