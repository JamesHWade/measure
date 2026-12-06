# Render a Validation Report to Document Format

Renders a `measure_validation_report` object to HTML, PDF, or Word
format using standardized Quarto templates. Templates follow either ICH
Q2(R2) or USP \<1225\> validation report structures.

## Usage

``` r
render_validation_report(
  report,
  output_file = NULL,
  output_format = c("html", "pdf", "docx"),
  template = c("ich_q2", "usp_1225"),
  output_dir = ".",
  include_plots = TRUE,
  include_raw_data = FALSE,
  open = interactive(),
  quiet = FALSE,
  ...
)
```

## Arguments

- report:

  A `measure_validation_report` object created by
  [`measure_validation_report()`](https://jameshwade.github.io/measure/dev/reference/measure_validation_report.md).

- output_file:

  Output file path. If NULL, uses the report title with appropriate
  extension.

- output_format:

  Output format: "html" (default), "pdf", or "docx". PDF requires a
  LaTeX installation (e.g., TinyTeX).

- template:

  Template style: "ich_q2" (default) for ICH Q2(R2) layout, or
  "usp_1225" for USP \<1225\> compendial layout.

- output_dir:

  Directory for output file. Default: current directory.

- include_plots:

  Logical; include diagnostic plots? Default: TRUE.

- include_raw_data:

  Logical; include raw data tables in appendix?

  Default: FALSE.

- open:

  Logical; open the rendered document? Default: TRUE in interactive
  sessions.

- quiet:

  Logical; suppress Quarto rendering messages? Default: FALSE.

- ...:

  Additional arguments passed to
  [`quarto::quarto_render()`](https://quarto-dev.github.io/quarto-r/reference/quarto_render.html).

## Value

Invisibly returns the path to the rendered document.

## Details

### Template Styles

**ICH Q2(R2) Template** (`template = "ich_q2"`):

- Organized by validation characteristic (specificity, linearity, etc.)

- Includes performance-based lifecycle considerations

- Structured for regulatory submission

**USP \<1225\> Template** (`template = "usp_1225"`):

- Compendial validation structure

- Category-based organization (I, II, III, IV)

- Emphasis on system suitability

### Requirements

- **HTML output**: Requires `quarto` package

- **PDF output**: Requires `quarto` package and LaTeX (TinyTeX
  recommended)

- **DOCX output**: Requires `quarto` package

Install Quarto from <https://quarto.org/docs/get-started/>. Install
TinyTeX with `quarto::quarto_install_tinytex()`.

## See also

[`measure_validation_report()`](https://jameshwade.github.io/measure/dev/reference/measure_validation_report.md)
to create the report object.

## Examples

``` r
# \donttest{
report <- measure_validation_report(
  title = "Method Validation Report",
  method_name = "HPLC Assay",
  analyst = "J. Smith"
)

render_validation_report(
  report,
  output_format = "html",
  output_dir = tempdir(),
  open = FALSE
)
#> ℹ Rendering validation report...
#> 
#> 
#> processing file: report.qmd
#> 1/51                            
#> 2/51 [setup]                    
#> 3/51                            
#> 4/51 [title-block]              
#> 5/51                            
#> 6/51 [method-description]       
#> 7/51                            
#> 8/51 [validation-summary]       
#> 9/51                            
#> 10/51 [conclusions-executive]    
#> 11/51                            
#> 12/51 [specificity-section]      
#> 13/51                            
#> 14/51 [calibration-section]      
#> 15/51                            
#> 16/51 [calibration-plot]         
#> 17/51                            
#> 18/51 [linearity-section]        
#> 19/51                            
#> 20/51 [range-section]            
#> 21/51                            
#> 22/51 [accuracy-section]         
#> 23/51                            
#> 24/51 [precision-section]        
#> 25/51                            
#> 26/51 [lod-loq-section]          
#> 27/51                            
#> 28/51 [robustness-section]       
#> 29/51                            
#> 30/51 [carryover-section]        
#> 31/51                            
#> 32/51 [sst-section]              
#> 33/51                            
#> 34/51 [stability-section]        
#> 35/51                            
#> 36/51 [uncertainty-section]      
#> 37/51                            
#> 38/51 [uncertainty-plot]         
#> 39/51                            
#> 40/51 [method-comparison-section]
#> 41/51                            
#> 42/51 [method-comparison-plot]   
#> 43/51                            
#> 44/51 [conclusions-section]      
#> 45/51                            
#> 46/51 [references-section]       
#> 47/51                            
#> 48/51 [provenance-section]       
#> 49/51                            
#> 50/51 [appendices-section]       
#> 51/51                            
#> output file: report.knit.md
#> 
#> pandoc 
#>   to: html
#>   output-file: /tmp/RtmpanX9hn/validation_report_1f4a1103f101/method_validation_report.html
#>   standalone: true
#>   embed-resources: true
#>   section-divs: true
#>   html-math-method: mathjax
#>   wrap: none
#>   default-image-extension: png
#>   toc: true
#>   toc-depth: 3
#>   number-sections: true
#>   
#> metadata
#>   document-css: false
#>   link-citations: true
#>   date-format: long
#>   lang: en
#>   title: Analytical Method Validation Report
#>   subtitle: ICH Q2(R2) Analytical Procedure Validation Report
#>   toc-location: left
#>   code-summary: Show code
#>   theme: cosmo
#>   output-file: method_validation_report.html
#>   
#> Output created: method_validation_report.html
#> 
#> 
#> ✔ Report saved to /tmp/RtmpanX9hn/method_validation_report.html
# }
```
