# Client-side column sorting for tables rendered inside `.phr-sortable`
# (click a header cell to sort, click again to reverse).
#' @noRd
#' @export
phr_table_sort_js <- "
(function() {
  if (window.phrSortInit) return; window.phrSortInit = true;
  var num = function(s) {
    var v = parseFloat(String(s).replace(/[,%\\s]/g, ''));
    return isNaN(v) ? null : v;
  };
  document.addEventListener('click', function(e) {
    var th = e.target.closest ? e.target.closest('.phr-sortable thead th') : null;
    if (!th) return;
    var table = th.closest('table'), row = th.parentNode;
    var heads = table.querySelectorAll('thead tr');
    if (row !== heads[heads.length - 1]) return;
    var idx = Array.prototype.indexOf.call(row.children, th);
    var dir = th.classList.contains('phr-asc') ? -1 : 1;
    Array.prototype.forEach.call(row.children, function(c) { c.classList.remove('phr-asc', 'phr-desc'); });
    th.classList.add(dir === 1 ? 'phr-asc' : 'phr-desc');
    var body = table.querySelector('tbody');
    var rows = Array.prototype.slice.call(body.querySelectorAll('tr'));
    rows.sort(function(a, b) {
      var x = (a.children[idx] || {}).textContent || '', y = (b.children[idx] || {}).textContent || '';
      var nx = num(x), ny = num(y);
      if (nx !== null && ny !== null) return (nx - ny) * dir;
      if (nx !== null) return -1;
      if (ny !== null) return 1;
      return x.localeCompare(y, undefined, {numeric: true}) * dir;
    });
    rows.forEach(function(r) { body.appendChild(r); });
  });
})();
"

# Provides robust helper functions for rhandsontable operations including:
# - Row insertion/removal within groups while preserving merged cells
# - Computing merge specifications for Handsontable
# - Summary value caching and restoration

# ---- Constants for internal use ----
# Used to handle NA and empty values uniquely in group merging
.MERGE_NA_PREFIX <- "__NA__"

.MERGE_EMPTY_PREFIX <- "__EMPTY__"

