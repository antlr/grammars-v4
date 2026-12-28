// A small, data-only query language for the Results table. Never evaluate user
// input as JavaScript. The same parser runs in the browser and in Node tests.
(function (root, factory) {
  const api = factory();
  if (typeof module === 'object' && module.exports) module.exports = api;
  else root.PerfTableQuery = api;
})(typeof globalThis !== 'undefined' ? globalThis : this, function () {
  'use strict';

  function columnKey(header) {
    return header.trim().replace(/\s+\([^()]*\)$/, '');
  }

  function measuredValue(text) {
    const value = String(text).trim();
    if (!value || value.toLowerCase().includes('n.a.')) return null;
    const match = value.match(/^[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:e[+-]?\d+)?/i);
    return match ? Number(match[0]) : null;
  }

  function tokenize(source) {
    const tokens = [];
    let at = 0;
    const push = (type, value, start) => tokens.push({type, value, at: start});
    while (at < source.length) {
      if (/\s/.test(source[at])) { at++; continue; }
      const start = at;
      const two = source.slice(at, at + 2);
      if (['&&', '||', '>=', '<=', '!=', '=~'].includes(two)) {
        push(two, two, start); at += 2; continue;
      }
      if ('(),=<>'.includes(source[at])) {
        push(source[at], source[at], start); at++; continue;
      }
      if (source[at] === '`') {
        at++;
        let value = '';
        while (at < source.length && source[at] !== '`') value += source[at++];
        if (at === source.length) throw new Error(`Unclosed column name at position ${start + 1}`);
        at++;
        push('identifier', value, start);
        continue;
      }
      if (source[at] === '"' || source[at] === "'") {
        const quote = source[at++];
        let value = '';
        let closed = false;
        while (at < source.length) {
          const char = source[at++];
          if (char === quote) { closed = true; break; }
          if (char === '\\') {
            if (at === source.length) break;
            const escaped = source[at++];
            value += ({n: '\n', r: '\r', t: '\t', '\\': '\\', '"': '"', "'": "'"}[escaped]
              ?? '\\' + escaped);
          } else value += char;
        }
        if (!closed) throw new Error(`Unclosed string at position ${start + 1}`);
        push('string', value, start);
        continue;
      }
      const number = source.slice(at).match(/^[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:e[+-]?\d+)?/i);
      if (number) {
        push('number', Number(number[0]), start); at += number[0].length; continue;
      }
      const word = source.slice(at).match(/^[A-Za-z_][A-Za-z_0-9]*/);
      if (word) {
        push('identifier', word[0], start); at += word[0].length; continue;
      }
      throw new Error(`Unexpected character '${source[at]}' at position ${at + 1}`);
    }
    push('end', '', at);
    return tokens;
  }

  function parse(source, headers) {
    const keys = headers.map(columnKey);
    if (new Set(keys).size !== keys.length) throw new Error('Table has duplicate column names');
    const lookup = new Map(keys.map(key => [key.toLowerCase(), key]));
    const tokens = tokenize(source);
    let position = 0;
    const peek = () => tokens[position];
    const accept = type => peek().type === type ? tokens[position++] : null;
    const keyword = word => peek().type === 'identifier' &&
      peek().value.toLowerCase() === word ? tokens[position++] : null;
    const fail = message => { throw new Error(`${message} at position ${peek().at + 1}`); };
    const expect = type => accept(type) || fail(`Expected '${type}'`);
    const resolve = name => lookup.get(name.toLowerCase()) || fail(`Unknown column '${name}'`);
    const column = () => resolve(expect('identifier').value);
    const literal = () => {
      const token = peek();
      if (['string', 'number', 'identifier'].includes(token.type)) {
        position++;
        return token.value;
      }
      return fail('Expected a value');
    };

    function comparison() {
      const key = column();
      if (keyword('is')) {
        const negate = !!keyword('not');
        if (!keyword('missing')) fail("Expected 'missing'");
        return {type: 'missing', key, negate};
      }
      if (keyword('between')) {
        const low = literal();
        if (!keyword('and')) fail("Expected 'and' in range");
        const high = literal();
        if (typeof low !== 'number' || typeof high !== 'number')
          fail('Range bounds must be numbers');
        return {type: 'between', key, low, high};
      }
      const op = peek().type;
      if (!['=', '!=', '=~', '>', '>=', '<', '<='].includes(op))
        fail('Expected a comparison operator');
      position++;
      const value = literal();
      let regex = null;
      if (op === '=~') {
        if (typeof value !== 'string') fail('Regex pattern must be a string');
        try { regex = new RegExp(value); }
        catch (error) { fail(`Invalid regex: ${error.message}`); }
      }
      if (['>', '>=', '<', '<='].includes(op) && typeof value !== 'number')
        fail('Ordered comparison requires a number');
      return {type: 'compare', key, op, value, regex};
    }

    function atom() {
      if (accept('(')) {
        const node = orExpr();
        expect(')');
        return node;
      }
      return comparison();
    }
    function notExpr() {
      return keyword('not') ? {type: 'not', child: notExpr()} : atom();
    }
    function andExpr() {
      let node = notExpr();
      while (accept('&&')) node = {type: 'and', left: node, right: notExpr()};
      return node;
    }
    function orExpr() {
      let node = andExpr();
      while (accept('||')) node = {type: 'or', left: node, right: andExpr()};
      return node;
    }

    let columns = null;
    if (keyword('select')) {
      expect('(');
      columns = [column()];
      while (accept(',')) columns.push(column());
      expect(')');
      columns = [...new Set(columns)];
    }
    let predicate = null;
    if (keyword('where')) predicate = orExpr();
    else if (!columns) predicate = orExpr();
    if (peek().type !== 'end') fail('Unexpected token');
    return {columns, predicate};
  }

  function evaluate(node, record) {
    if (!node) return true;
    if (node.type === 'and') return evaluate(node.left, record) && evaluate(node.right, record);
    if (node.type === 'or') return evaluate(node.left, record) || evaluate(node.right, record);
    if (node.type === 'not') return !evaluate(node.child, record);
    const raw = record[node.key] ?? '';
    const missing = !String(raw).trim() || String(raw).toLowerCase().includes('n.a.');
    if (node.type === 'missing') return node.negate ? !missing : missing;
    if (missing) return false;
    const numeric = measuredValue(raw);
    if (node.type === 'between') return numeric !== null && numeric >= node.low && numeric <= node.high;
    const value = node.value;
    if (node.op === '=~') return node.regex.test(String(raw));
    if (typeof value === 'number') {
      if (numeric === null) return false;
      return ({'=': numeric === value, '!=': numeric !== value,
        '>': numeric > value, '>=': numeric >= value,
        '<': numeric < value, '<=': numeric <= value})[node.op];
    }
    if (node.op === '=' || node.op === '!=') {
      const equal = String(raw).trim().toLowerCase() === String(value).toLowerCase();
      return node.op === '=' ? equal : !equal;
    }
    return false;
  }

  return {columnKey, measuredValue, parse, evaluate};
});
