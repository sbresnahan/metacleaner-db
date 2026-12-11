/* Client-side column sorting for Shiny-rendered tables in .table-scroll blocks.
 * Dependency-free; uses event delegation on document, so it needs no per-table
 * initialisation and keeps working after Shiny replaces table HTML. */
(function () {
  "use strict";

  var NUMERIC = /^[+-]?(\d+(\.\d*)?|\.\d+)([eE][+-]?\d+)?$/;

  function cell_text(cell) {
    return ((cell && cell.textContent) || "").trim();
  }

  function numeric_value(text) {
    var cleaned = text.replace(/[,\s]/g, "");
    if (!NUMERIC.test(cleaned)) return null;
    var value = Number(cleaned);
    return isNaN(value) ? null : value;
  }

  function header_cells(table) {
    var rows = table.tHead ? table.tHead.rows : [];
    return rows.length ? Array.prototype.slice.call(rows[rows.length - 1].cells) : [];
  }

  function clear_indicators(table, keep) {
    Array.prototype.forEach.call(header_cells(table), function (cell) {
      if (cell !== keep) cell.removeAttribute("aria-sort");
    });
  }

  function sort_table(table, th) {
    var index = header_cells(table).indexOf(th);
    var tbody = table.tBodies[0];
    if (index < 0 || !tbody) return;
    var rows = Array.prototype.slice.call(tbody.rows);
    if (rows.length < 2) return;

    var ascending = th.getAttribute("aria-sort") !== "ascending";

    // A column is numeric when every non-empty cell parses as a number
    // after thousands separators and spaces are stripped.
    var texts = rows.map(function (row) {
      return cell_text(row.cells[index]);
    });
    var numeric = texts.every(function (text) {
      return text === "" || numeric_value(text) !== null;
    });

    var keys = texts.map(function (text) {
      return numeric ? numeric_value(text) : text.toLowerCase();
    });

    var order = rows.map(function (row, i) { return i; });
    order.sort(function (a, b) {
      var ka = keys[a], kb = keys[b];
      if (numeric) {
        if (ka === null && kb === null) return a - b;
        if (ka === null) return 1;  // empty cells always sort last
        if (kb === null) return -1;
        if (ka !== kb) return ascending ? ka - kb : kb - ka;
        return a - b;
      }
      if (ka !== kb) {
        var cmp = ka < kb ? -1 : 1;
        return ascending ? cmp : -cmp;
      }
      return a - b;
    });

    for (var i = 0; i < order.length; i++) tbody.appendChild(rows[order[i]]);

    clear_indicators(table, th);
    th.setAttribute("aria-sort", ascending ? "ascending" : "descending");
  }

  document.addEventListener("click", function (event) {
    var target = event.target;
    if (!target || !target.closest) return;
    var th = target.closest("th");
    if (!th) return;
    var table = th.closest("table");
    if (!table || !table.closest(".table-scroll")) return;
    sort_table(table, th);
  });
})();
