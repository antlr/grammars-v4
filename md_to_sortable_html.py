#!/usr/bin/env python3
"""Convert a Markdown file with tables into a sortable, queryable HTML page."""
import re, sys, html as html_mod
from pathlib import Path
from urllib.parse import quote

def md_inline(s):
    """Convert basic Markdown inline formatting to HTML."""
    s = html_mod.escape(s)
    s = re.sub(r'\[([^\]]+)\]\(([^)]+)\)', r'<a href="\2">\1</a>', s)
    s = re.sub(r'\*\*(.+?)\*\*', r'<strong>\1</strong>', s)
    s = re.sub(r'`([^`]+)`', r'<code>\1</code>', s)
    return s

def parse_num(s):
    s = s.strip()
    if 'n.a.' in s:
        return None
    m = re.match(r'([\d.]+(?:e[+\-]\d+)?)', s)
    if m:
        try:
            return float(m.group(1))
        except Exception:
            pass
    return None

src = open(sys.argv[1], encoding='utf-8').read()
lines = src.splitlines()

h = html_mod.escape

# Preserve Markdown blocks in their original order.
title = ""
blocks = []       # ('heading', level, text), ('paragraph', text), ('table', table)
tables = []
cur_heading = ""
paragraph = []
current_table = None

def flush_paragraph():
    global paragraph
    if paragraph:
        blocks.append(('paragraph', ' '.join(paragraph)))
        paragraph = []

def flush_table():
    global current_table
    if current_table is not None and current_table['headers'] is not None:
        tables.append(current_table)
        blocks.append(('table', current_table))
    current_table = None

for line in lines:
    heading = re.match(r'^(#{1,6})\s+(.*)$', line)
    if heading:
        flush_paragraph()
        flush_table()
        level = len(heading.group(1))
        text = heading.group(2).strip()
        blocks.append(('heading', level, text))
        cur_heading = text
        if not title:
            title = text
        continue

    if line.startswith('|'):
        flush_paragraph()
        if current_table is None:
            current_table = {'heading': cur_heading, 'headers': None, 'rows': []}
        cells = [c.strip() for c in line.split('|')[1:-1]]
        if not cells or all(re.fullmatch(r'[-: ]+', c) for c in cells):
            continue
        if current_table['headers'] is None:
            current_table['headers'] = cells
        else:
            current_table['rows'].append(cells)
        continue

    flush_table()
    if not line.strip():
        flush_paragraph()
    else:
        paragraph.append(line.strip())

flush_paragraph()
flush_table()

if not tables:
    sys.exit("No tables found in " + sys.argv[1])

# Prefer the Results table even when a small run has fewer rows than the column key.
sortable_idx = next((i for i, tbl in enumerate(tables) if tbl['heading'] == 'Results'),
                    max(range(len(tables)), key=lambda i: len(tables[i]['rows'])))

def is_numeric_col(rows, i):
    values = [r[i].strip() for r in rows if i < len(r)]
    present = [v for v in values if v and 'n.a.' not in v]
    return bool(present) and all(parse_num(v) is not None for v in present)

def render_cell(tbl, column, value):
    if (tbl['heading'] == 'Results' and
            column < len(tbl['headers']) and tbl['headers'][column] in ('Grammar', 'Grammar Name')):
        url = 'https://github.com/antlr/grammars-v4/tree/master/' + quote(value, safe='/')
        return f'<a href="{html_mod.escape(url, quote=True)}">{md_inline(value)}</a>'
    if (column < len(tbl['headers']) and
            tbl['headers'][column] in ('Combined', 'Left-Factorable')):
        normalized = value.strip().lower()
        if normalized in ('yes', 'no'):
            return f'<span class="combined-{normalized}">{normalized}</span>'
    return md_inline(value)

def column_key(label):
    return label.strip().strip('`').split()[0]

def render_static_table(tbl):
    out = ''

    is_column_key = tbl['heading'] == 'Column key' and 'Label' in tbl['headers']
    result_keys = {column_key(header) for header in tables[sortable_idx]['headers']}
    table_id = ' id="column-key"' if is_column_key else ''
    out += f'<table class="key-table"{table_id}>\n<thead><tr>'
    if is_column_key:
        out += '<th>Display</th>'
    out += ''.join(f'<th>{md_inline(c)}</th>' for c in tbl['headers'])
    out += '</tr></thead>\n<tbody>\n'
    for row in tbl['rows']:
        out += '<tr>'
        if is_column_key:
            key = column_key(row[0]) if row else ''
            if key in result_keys:
                escaped_key = html_mod.escape(key, quote=True)
                out += (f'<td class="display-toggle"><input type="checkbox" checked '
                        f'data-column-key="{escaped_key}" aria-label="Display {escaped_key} column"></td>')
            else:
                out += '<td></td>'
        out += ''.join(f'<td style="text-align:left">{render_cell(tbl, i, c)}</td>'
                       for i, c in enumerate(row)) + '</tr>\n'
    out += '</tbody>\n</table>\n'
    return out

def comparison_classes(headers, row):
    """Highlight the best and worst available mean within each metric group."""
    classes = {}
    for names, lower_is_better in (
        ({header.split()[0] for header in headers if header.startswith('TT')}, True),
        ({header.split()[0] for header in headers if header.startswith('PR')}, False),
    ):
        values = {
            i: parse_num(row[i])
            for i, header in enumerate(headers)
            if header.split()[0] in names and i < len(row)
        }
        values = {i: value for i, value in values.items() if value is not None}
        if len(values) < 2 or min(values.values()) == max(values.values()):
            continue
        best = min(values.values()) if lower_is_better else max(values.values())
        worst = max(values.values()) if lower_is_better else min(values.values())
        for i, value in values.items():
            if value == best:
                classes[i] = 'metric-best'
            elif value == worst:
                classes[i] = 'metric-worst'
    return classes

def render_sortable_table(tbl, table_id, export_name):
    headers = tbl['headers']
    rows = tbl['rows']
    numeric_cols = [hdr not in ('Combined', 'Left-Factorable') and is_numeric_col(rows, i)
                    for i, hdr in enumerate(headers)]

    main_metric = 'TTCSharp' if 'TTCSharp (s)' in headers else 'PRCSharp'
    interpreter_metric = 'TTAllStar' if main_metric.startswith('TT') else 'PRAllStar'
    examples = [
        ('SQL grammars',
         f'select(`Grammar Name`, {main_metric}, Ambiguities) '
         'where `Grammar Name` =~ "^sql/"'),
        ('Ambiguities',
         'select(`Grammar Name`, Ambiguities, Coverage) where Ambiguities > 0'),
        ('Low coverage without actions',
         'select(`Grammar Name`, Coverage, Actions) where Coverage < 50 && Actions = 0'),
        ('Unavailable interpreter metric',
         f'select(`Grammar Name`, {interpreter_metric}, Actions) '
         f'where {interpreter_metric} is missing'),
    ]

    out = ('<form id="table-query" class="table-query">\n'
           '<label for="query-expression">Query Results</label>\n'
           '<textarea id="query-expression" rows="2" spellcheck="false" '
           'placeholder="select(`Grammar Name`, TTCSharp) where TTCSharp >= 1"></textarea>\n'
           '<button type="submit">Apply</button>\n'
           '<button type="button" id="query-reset">Reset</button>\n'
           '<span id="query-status" role="status" aria-live="polite"></span>\n'
           '<p>Use <code>select(...)</code> for columns and <code>where</code> for rows. '
           'Comparisons: <code>= != =~ &gt; &gt;= &lt; &lt;= between ... and ... is missing</code>; '
           'combine them with <code>not</code>, <code>&amp;&amp;</code>, <code>||</code>, and parentheses. '
           'Metric comparisons use the mean before ±. Hidden columns remain queryable. '
           'Apply updates the URL for sharing.</p>\n'
           '</form>\n'
           '<nav class="query-examples" aria-label="Example table queries">Example selections: ')
    out += ' · '.join(
        f'<a href="#select={quote(expression, safe="")}" title="{h(expression, quote=True)}">'
        f'{h(label)}</a>' for label, expression in examples)
    out += ('</nav>\n'
            f'<table id="{h(table_id)}" data-sortable="true" '
            f'data-export-name="{h(export_name)}">\n<thead><tr>\n')
    for i, hdr in enumerate(headers):
        cls = ' class="row-number"' if hdr == 'Number' else ''
        num = 'true' if numeric_cols[i] else 'false'
        key = h(column_key(hdr))
        out += (f'  <th{cls} data-column-key="{key}" data-numeric="{num}" draggable="true" '
                f'tabindex="0" aria-sort="none">{h(hdr)}</th>\n')
    out += '</tr></thead>\n<tbody>\n'
    for row in rows:
        classes = comparison_classes(headers, row)
        out += '<tr>' + ''.join(
            f'<td class="{classes[i]}">{render_cell(tbl, i, c)}</td>'
            if i in classes else f'<td>{render_cell(tbl, i, c)}</td>'
            for i, c in enumerate(row)) + '</tr>\n'
    out += '</tbody>\n</table>\n'
    out += '<script>\n' + QUERY_JS + '\n' + SORTABLE_JS + '\n</script>\n'
    return out

QUERY_JS = Path(__file__).with_name('perf_table_query.js').read_text(encoding='utf-8')
SORTABLE_JS = Path(__file__).with_name('sortable_table.js').read_text(encoding='utf-8')
toolbar = '<div class="table-tools" role="group" aria-label="Export report">\n'
toolbar += '<span>Export report:</span>\n'
for fmt, label in [('csv', 'CSV'), ('xlsx', 'Excel'), ('tsv', 'TSV'), ('json', 'JSON')]:
    toolbar += f'<button type="button" data-export="{fmt}">{label}</button>\n'
toolbar += '<span class="table-hint">Drag column headers to reorder.</span>\n</div>\n'

body = ''
for block in blocks:
    if block[0] == 'heading':
        _, level, text = block
        body += f'<h{level}>{md_inline(text)}</h{level}>\n'
    elif block[0] == 'paragraph':
        body += f'<p>{md_inline(block[1])}</p>\n'
    else:
        tbl = block[1]
        body += (render_sortable_table(tbl, 'perf-table', Path(sys.argv[1]).stem)
                 if tables[sortable_idx] is tbl else render_static_table(tbl))

out = f"""<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<title>{h(title)}</title>
<style>
  body {{ font-family: sans-serif; padding: 1em; }}
  h2, h3 {{ margin-bottom: 0.4em; }}
  table {{ border-collapse: collapse; font-size: 0.85em; margin-bottom: 1.5em; }}
  th, td {{ border: 1px solid #ccc; padding: 4px 10px; white-space: nowrap; }}
  th {{ background: #eef; }}
  .table-tools {{ display: flex; align-items: center; flex-wrap: wrap; gap: 0.5em; margin: 1em 0 0.6em; }}
  .table-tools button {{ padding: 0.3em 0.8em; cursor: pointer; }}
  .table-hint {{ color: #555; margin-left: 0.5em; }}
  .table-query {{ display: flex; align-items: center; flex-wrap: wrap; gap: 0.5em; margin: 0.8em 0; }}
  .table-query label {{ font-weight: 600; }}
  .table-query textarea {{ flex: 1 1 38em; font: 0.9em monospace; padding: 0.4em; }}
  .table-query button {{ padding: 0.3em 0.8em; cursor: pointer; }}
  .table-query p {{ flex-basis: 100%; margin: 0; color: #555; font-size: 0.85em; }}
  .query-examples {{ margin: 0.5em 0 0.9em; font-size: 0.9em; }}
  #query-status.query-error {{ color: #9e2525; }}
  #perf-table tr.query-hidden {{ display: none; }}
  #perf-table th {{ cursor: grab; user-select: none; }}
  #perf-table th:hover {{ background: #ccf; }}
  #perf-table th.dragging {{ opacity: 0.5; }}
  #perf-table th.drop-before {{ box-shadow: inset 3px 0 #2864c5; }}
  #perf-table th.drop-after {{ box-shadow: inset -3px 0 #2864c5; }}
  #perf-table th:focus-visible {{ outline: 2px solid #2864c5; }}
  th.asc::after {{ content: " \\25B2"; }}
  th.desc::after {{ content: " \\25BC"; }}
  tr:nth-child(even) td {{ background: #f7f7f7; }}
  td {{ text-align: right; }}
  td:first-child {{ text-align: left; }}
  .key-table td {{ text-align: left; }}
  .key-table td.display-toggle {{ text-align: center; }}
  #perf-table .column-hidden {{ display: none; }}
  .combined-yes {{ color: #176b38; font-weight: 600; }}
  .combined-no {{ color: #8d2932; font-weight: 600; }}
  #perf-table td.metric-best {{ background: #d9f2df; color: #176b38; font-weight: 600; }}
  #perf-table td.metric-worst {{ background: #f9dddd; color: #8d2932; font-weight: 600; }}
</style>
</head>
<body>
{toolbar}<main id="report-content">
{body}</main>
</body>
</html>
"""

out_path = str(Path(sys.argv[1]).with_suffix('.html'))
open(out_path, 'w', encoding='utf-8', newline='\n').write(out)
print(f"Written: {out_path}")
