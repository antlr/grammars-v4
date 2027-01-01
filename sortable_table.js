(function () {
  const table = document.querySelector('table[data-sortable]');
  const tools = document.querySelector('.table-tools');
  if (!table || !tools) return;

  const query = window.PerfTableQuery;
  const headers = Array.from(table.tHead.rows[0].cells);
  const numberHeader = headers.find(th => th.textContent.trim() === 'Number');
  const checkboxes = Array.from(document.querySelectorAll('#column-key input[data-column-key]'));
  // Preserve values under their original column names before sorting or dragging
  // changes cell positions. Column visibility never changes this source data.
  const sourceRows = Array.from(table.tBodies[0].rows, row => ({
    row,
    values: Object.fromEntries(headers.map((header, index) =>
      [query.columnKey(header.textContent), row.cells[index].textContent.trim()]))
  }));
  let queryColumns = null;
  let sortedHeader = null;
  let direction = 1;
  let draggedHeader = null;
  let suppressSortUntil = 0;

  function metricValue(text) {
    return query.measuredValue(text);
  }

  function recolorMetrics() {
    const metricGroups = [
      {prefix: 'TT', lowerIsBetter: true},
      {prefix: 'PR', lowerIsBetter: false}
    ];
    for (const row of table.tBodies[0].rows) {
      for (const cell of row.cells) cell.classList.remove('metric-best', 'metric-worst');
      if (row.classList.contains('query-hidden')) continue;
      for (const group of metricGroups) {
        const values = headers.flatMap(header => {
          if (header.classList.contains('column-hidden') ||
              !header.dataset.columnKey.startsWith(group.prefix)) return [];
          const cell = row.cells[header.cellIndex];
          const value = metricValue(cell.textContent);
          return value === null ? [] : [{cell, value}];
        });
        if (values.length < 2) continue;
        const numbers = values.map(item => item.value);
        const low = Math.min(...numbers);
        const high = Math.max(...numbers);
        if (low === high) continue;
        for (const item of values) {
          if (item.value === (group.lowerIsBetter ? low : high)) {
            item.cell.classList.add('metric-best');
          } else if (item.value === (group.lowerIsBetter ? high : low)) {
            item.cell.classList.add('metric-worst');
          }
        }
      }
    }
  }

  function applyColumnVisibility() {
    for (const header of headers) {
      const key = query.columnKey(header.textContent);
      const checkbox = checkboxes.find(item => item.dataset.columnKey === header.dataset.columnKey);
      const visible = queryColumns ? queryColumns.has(key) : !checkbox || checkbox.checked;
      for (const row of table.rows) {
        row.cells[header.cellIndex].classList.toggle('column-hidden', !visible);
      }
    }
    recolorMetrics();
  }

  checkboxes.forEach(input => input.addEventListener('change', applyColumnVisibility));

  function renumberRows() {
    let number = 0;
    for (const row of table.tBodies[0].rows) {
      if (numberHeader) row.cells[numberHeader.cellIndex].textContent =
        row.classList.contains('query-hidden') ? '' : String(++number);
    }
  }

  const queryForm = document.getElementById('table-query');
  const queryInput = document.getElementById('query-expression');
  const queryStatus = document.getElementById('query-status');
  function queryFromUrl() {
    const parameters = new URLSearchParams(window.location.hash.slice(1));
    return parameters.get('select') ?? parameters.get('query');
  }
  function updateQueryUrl(expression) {
    const url = new URL(window.location.href);
    url.hash = expression ? new URLSearchParams({select: expression}).toString() : '';
    window.history.replaceState(null, '', url);
  }
  function resetQuery(updateUrl = true) {
    queryInput.value = '';
    queryColumns = null;
    sourceRows.forEach(item => item.row.classList.remove('query-hidden'));
    checkboxes.forEach(input => { input.disabled = false; });
    applyColumnVisibility();
    renumberRows();
    queryStatus.classList.remove('query-error');
    queryStatus.textContent = `${sourceRows.length} rows`;
    if (updateUrl) updateQueryUrl('');
  }
  function applyQuery(updateUrl = true) {
    const expression = queryInput.value.trim();
    if (!expression) { resetQuery(updateUrl); return; }
    try {
      const result = query.parse(expression, headers.map(header => header.textContent.trim()));
      const matched = sourceRows.map(item => query.evaluate(result.predicate, item.values));
      queryColumns = result.columns ? new Set(result.columns) : null;
      sourceRows.forEach((item, index) => item.row.classList.toggle('query-hidden', !matched[index]));
      checkboxes.forEach(input => { input.disabled = queryColumns !== null; });
      applyColumnVisibility();
      renumberRows();
      queryStatus.classList.remove('query-error');
      queryStatus.textContent = `${matched.filter(Boolean).length} of ${sourceRows.length} rows`;
      if (updateUrl) updateQueryUrl(expression);
    } catch (error) {
      queryStatus.classList.add('query-error');
      queryStatus.textContent = error.message;
    }
  }
  queryForm.addEventListener('submit', event => {
    event.preventDefault();
    applyQuery();
  });
  document.getElementById('query-reset').addEventListener('click', () => resetQuery());
  function restoreQueryFromUrl() {
    const expression = queryFromUrl();
    if (expression === null) resetQuery(false);
    else {
      queryInput.value = expression;
      applyQuery(false);
    }
  }
  window.addEventListener('hashchange', restoreQueryFromUrl);
  restoreQueryFromUrl();

  function parseValue(text, numeric) {
    const value = text.trim();
    if (!numeric) return value.toLowerCase();
    if (value.includes('n.a.')) return -Infinity;
    const match = value.match(/^([\d.]+(?:e[+\-]\d+)?)/);
    return match ? Number(match[1]) : -Infinity;
  }

  function sortBy(header) {
    if (header === numberHeader) return;
    direction = sortedHeader === header ? -direction : 1;
    sortedHeader = header;
    headers.forEach(th => {
      th.classList.remove('asc', 'desc');
      th.setAttribute('aria-sort', 'none');
    });
    header.classList.add(direction === 1 ? 'asc' : 'desc');
    header.setAttribute('aria-sort', direction === 1 ? 'ascending' : 'descending');
    const column = header.cellIndex;
    const numeric = header.dataset.numeric === 'true';
    const body = table.tBodies[0];
    const rows = Array.from(body.rows);
    rows.sort((a, b) => {
      const left = parseValue(a.cells[column].textContent, numeric);
      const right = parseValue(b.cells[column].textContent, numeric);
      return left < right ? -direction : left > right ? direction : 0;
    });
    rows.forEach(row => {
      body.appendChild(row);
    });
    renumberRows();
  }

  function clearDropMarks() {
    headers.forEach(th => th.classList.remove('drop-before', 'drop-after'));
  }

  for (const header of headers) {
    header.addEventListener('click', () => {
      if (Date.now() >= suppressSortUntil) sortBy(header);
    });
    header.addEventListener('keydown', event => {
      if (event.key === 'Enter' || event.key === ' ') {
        event.preventDefault();
        sortBy(header);
      }
    });
    header.addEventListener('dragstart', event => {
      draggedHeader = header;
      event.dataTransfer.effectAllowed = 'move';
      event.dataTransfer.setData('text/plain', header.textContent);
      header.classList.add('dragging');
    });
    header.addEventListener('dragover', event => {
      if (!draggedHeader || draggedHeader === header) return;
      event.preventDefault();
      event.dataTransfer.dropEffect = 'move';
      clearDropMarks();
      const midpoint = header.getBoundingClientRect().left + header.offsetWidth / 2;
      header.classList.add(event.clientX >= midpoint ? 'drop-after' : 'drop-before');
    });
    header.addEventListener('drop', event => {
      if (!draggedHeader || draggedHeader === header) return;
      event.preventDefault();
      const after = header.classList.contains('drop-after');
      const from = draggedHeader.cellIndex;
      const to = header.cellIndex;
      for (const row of table.rows) {
        const cell = row.cells[from];
        const target = row.cells[to];
        row.insertBefore(cell, after ? target.nextSibling : target);
      }
      suppressSortUntil = Date.now() + 350;
      clearDropMarks();
    });
    header.addEventListener('dragend', () => {
      header.classList.remove('dragging');
      clearDropMarks();
      draggedHeader = null;
    });
  }

  function currentData() {
    const visibleIndices = Array.from(table.tHead.rows[0].cells)
      .flatMap((cell, index) => cell.classList.contains('column-hidden') ? [] : [index]);
    const headerRow = visibleIndices.map(index => table.tHead.rows[0].cells[index].textContent.trim());
    const rows = Array.from(table.tBodies[0].rows)
      .filter(row => !row.classList.contains('query-hidden')).map(row =>
      visibleIndices.map(index => row.cells[index].textContent.trim()));
    return [headerRow, ...rows];
  }

  function currentSummary() {
    const summary = [];
    const report = document.getElementById('report-content');
    for (const element of report.children) {
      if (element === table) break;
      if (/^H[1-6]$/.test(element.tagName)) {
        summary.push({type: 'heading', level: Number(element.tagName.slice(1)),
          text: element.textContent.trim()});
      } else if (element.tagName === 'P') {
        summary.push({type: 'paragraph', text: element.textContent.trim()});
      } else if (element.tagName === 'TABLE') {
        summary.push({type: 'table',
          headers: Array.from(element.tHead.rows[0].cells, cell => cell.textContent.trim()),
          rows: Array.from(element.tBodies[0].rows, row =>
            Array.from(row.cells, cell => {
              const checkbox = cell.querySelector('input[type="checkbox"]');
              return checkbox ? (checkbox.checked ? 'yes' : 'no') : cell.textContent.trim();
            }))});
      }
    }
    return summary;
  }

  function summaryRows(summary) {
    const rows = [];
    for (const block of summary) {
      if (block.type === 'table') {
        rows.push(block.headers, ...block.rows, []);
      } else {
        rows.push([block.text]);
      }
    }
    return rows;
  }

  function download(data, name, type) {
    const blob = data instanceof Blob ? data : new Blob([data], {type});
    const url = URL.createObjectURL(blob);
    const link = document.createElement('a');
    link.href = url;
    link.download = name;
    document.body.appendChild(link);
    link.click();
    link.remove();
    setTimeout(() => URL.revokeObjectURL(url), 30000);
  }

  function escapeXml(value) {
    return String(value).replace(/&/g, '&amp;').replace(/</g, '&lt;')
      .replace(/>/g, '&gt;').replace(/"/g, '&quot;').replace(/'/g, '&apos;');
  }

  function columnName(index) {
    let name = '';
    for (let n = index + 1; n > 0; n = Math.floor((n - 1) / 26)) {
      name = String.fromCharCode(65 + (n - 1) % 26) + name;
    }
    return name;
  }

  // Write an uncompressed ZIP, so Excel export works without a network library.
  function zipFiles(files) {
    const encoder = new TextEncoder();
    const local = [];
    const central = [];
    let offset = 0;
    let centralSize = 0;
    for (const [name, content] of Object.entries(files)) {
      const filename = encoder.encode(name);
      const bytes = encoder.encode(content);
      let crc = 0xffffffff;
      for (const byte of bytes) {
        crc ^= byte;
        for (let bit = 0; bit < 8; bit++) {
          crc = (crc >>> 1) ^ (crc & 1 ? 0xedb88320 : 0);
        }
      }
      crc = (crc ^ 0xffffffff) >>> 0;
      const head = new Uint8Array(30 + filename.length);
      const view = new DataView(head.buffer);
      view.setUint32(0, 0x04034b50, true);
      view.setUint16(4, 20, true);
      view.setUint16(6, 0x0800, true);
      view.setUint32(14, crc, true);
      view.setUint32(18, bytes.length, true);
      view.setUint32(22, bytes.length, true);
      view.setUint16(26, filename.length, true);
      head.set(filename, 30);
      local.push(head, bytes);

      const directory = new Uint8Array(46 + filename.length);
      const dir = new DataView(directory.buffer);
      dir.setUint32(0, 0x02014b50, true);
      dir.setUint16(4, 20, true);
      dir.setUint16(6, 20, true);
      dir.setUint16(8, 0x0800, true);
      dir.setUint32(16, crc, true);
      dir.setUint32(20, bytes.length, true);
      dir.setUint32(24, bytes.length, true);
      dir.setUint16(28, filename.length, true);
      dir.setUint32(42, offset, true);
      directory.set(filename, 46);
      central.push(directory);
      centralSize += directory.length;
      offset += head.length + bytes.length;
    }
    const end = new Uint8Array(22);
    const footer = new DataView(end.buffer);
    footer.setUint32(0, 0x06054b50, true);
    footer.setUint16(8, central.length, true);
    footer.setUint16(10, central.length, true);
    footer.setUint32(12, centralSize, true);
    footer.setUint32(16, offset, true);
    return new Blob([...local, ...central, end], {
      type: 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet'
    });
  }

  function worksheetXml(data) {
    const cells = data.map((row, rowIndex) => {
      const items = row.map((value, columnIndex) => {
        const ref = columnName(columnIndex) + (rowIndex + 1);
        if (rowIndex > 0 && /^-?(?:\d+\.?\d*|\.\d+)(?:[eE][+\-]?\d+)?$/.test(value)) {
          return `<c r="${ref}"><v>${value}</v></c>`;
        }
        return `<c r="${ref}" t="inlineStr"><is><t>${escapeXml(value)}</t></is></c>`;
      }).join('');
      return `<row r="${rowIndex + 1}">${items}</row>`;
    }).join('');
    return '<?xml version="1.0" encoding="UTF-8"?>' +
      '<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">' +
      `<sheetData>${cells}</sheetData></worksheet>`;
  }

  function excelFile(summary, data) {
    return zipFiles({
      '[Content_Types].xml': '<?xml version="1.0" encoding="UTF-8"?>' +
        '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' +
        '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' +
        '<Default Extension="xml" ContentType="application/xml"/>' +
        '<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>' +
        '<Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>' +
        '<Override PartName="/xl/worksheets/sheet2.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>' +
        '</Types>',
      '_rels/.rels': '<?xml version="1.0" encoding="UTF-8"?>' +
        '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' +
        '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/>' +
        '</Relationships>',
      'xl/workbook.xml': '<?xml version="1.0" encoding="UTF-8"?>' +
        '<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ' +
        'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">' +
        '<bookViews><workbookView activeTab="0"/></bookViews>' +
        '<sheets><sheet name="Results" sheetId="1" r:id="rId1"/>' +
        '<sheet name="Summary" sheetId="2" r:id="rId2"/></sheets></workbook>',
      'xl/_rels/workbook.xml.rels': '<?xml version="1.0" encoding="UTF-8"?>' +
        '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' +
        '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/>' +
        '<Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet2.xml"/>' +
        '</Relationships>',
      'xl/worksheets/sheet1.xml': worksheetXml(data),
      'xl/worksheets/sheet2.xml': worksheetXml(summaryRows(summary))
    });
  }

  const baseName = table.dataset.exportName || 'results';
  tools.querySelectorAll('button[data-export]').forEach(button => {
    button.addEventListener('click', () => {
      const data = currentData();
      const summary = currentSummary();
      const format = button.dataset.export;
      if (format === 'xlsx') {
        download(excelFile(summary, data), `${baseName}.xlsx`);
      } else if (format === 'json') {
        const records = data.slice(1).map(row =>
          Object.fromEntries(data[0].map((name, i) => [name, row[i] ?? ''])));
        download(JSON.stringify({summary, results: records}, null, 2) + '\n',
          `${baseName}.json`, 'application/json;charset=utf-8');
      } else {
        const separator = format === 'csv' ? ',' : '\t';
        const rows = [...summaryRows(summary), [], ...data];
        const text = rows.map(row => row.map(value => {
          // Keep CSV values inert when opened in a spreadsheet.
          const safe = /^[\s]*[=+@]/.test(value) ? "'" + value : value;
          return format === 'csv' ? '"' + safe.replace(/"/g, '""') + '"'
            : safe.replace(/[\t\r\n]/g, ' ');
        }).join(separator)).join('\r\n') + '\r\n';
        download('\ufeff' + text, `${baseName}.${format}`, 'text/plain;charset=utf-8');
      }
    });
  });
})();
