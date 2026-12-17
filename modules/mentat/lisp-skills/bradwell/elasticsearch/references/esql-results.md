# Read ES|QL and document results

- QUERY returns a RESULT: RESULT-ROWS gives vectors (use AREF); (es:column result "name").
- Jobs keep only printed text: compute inside or save rows in a DEFVAR.
- ES|QL caps at 1000 rows without LIMIT. FIRST and LAST fail as aliases; use t0, t1.
- DOCUMENTS reads _source fields ES|QL omits (e.g. attributes); needs explicit
  fields; WHERE is an alist of term filters or Query DSL; results in es:*last*.
  _source keeps OTel names (resource.attributes.service.name). Check count,
  timeout and shard-failure notices.
- es:mcp "observability_get_logs" gives categories, histogram and samples.
- Dashboards: (es:saved-object "dashboard" ID), parse attributes.panelsJSON.
