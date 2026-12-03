# phrshiny

Reusable Shiny components, helpers and assets shared by applications built on
`phr` and `phrutils` (e.g. iphraApp). Components use the `phr_` / `phr-` prefix
and take their app-specific content as arguments.

```r
ui <- fluidPage(tags$head(phrshiny::phr_use_assets()), phrshiny::phr_card("Hi", title = "Card"))
```
