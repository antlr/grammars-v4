const assert = require('node:assert/strict');
const {test} = require('node:test');
const query = require('./perf_table_query.js');

const headers = [
  'Number', 'Grammar Name', 'Combined', 'Coverage', 'Ambiguities',
  'TTCSharp (s)', 'TTAllStar (s)'
];
const row = {
  Number: '1', 'Grammar Name': 'sql/mysql/Oracle', Combined: 'yes',
  Coverage: '74.5%', Ambiguities: '3', TTCSharp: '1.25 ± 0.03',
  TTAllStar: 'n.a. ± n.a.'
};
const matches = source => query.evaluate(query.parse(source, headers).predicate, row);

test('projection, regex, numeric mean, and range', () => {
  const result = query.parse(
    'select(`Grammar Name`, TTCSharp, Ambiguities) where `Grammar Name` =~ "^sql/" && TTCSharp between 1 and 2',
    headers);
  assert.deepEqual(result.columns, ['Grammar Name', 'TTCSharp', 'Ambiguities']);
  assert.equal(query.evaluate(result.predicate, row), true);
  assert.equal(matches('TTCSharp < 1.25'), false);
  assert.equal(matches('Coverage >= 74.5'), true);
  assert.equal(matches('`Grammar Name` =~ "^sql/\\\\w+/"'), true);
});

test('not binds before &&, which binds before ||; parentheses override', () => {
  assert.equal(matches('Combined = no || Ambiguities > 0 && not (Coverage < 80)'), false);
  assert.equal(matches('(Combined = no || Ambiguities > 0) && not (Coverage > 80)'), true);
  assert.equal(matches('not (Combined = no || Ambiguities < 3)'), true);
});

test('missing values do not pass numeric or inequality comparisons', () => {
  assert.equal(matches('TTAllStar > 0'), false);
  assert.equal(matches('TTAllStar != 1'), false);
  assert.equal(matches('TTAllStar is missing'), true);
  assert.equal(matches('TTCSharp is not missing'), true);
});

test('query validates columns, syntax, and regex before changing the view', () => {
  assert.throws(() => query.parse('Unknown > 1', headers), /Unknown column/);
  assert.throws(() => query.parse('TTCSharp > 1 &&', headers), /Expected/);
  assert.throws(() => query.parse('`Grammar Name` =~ "["', headers), /Invalid regex/);
  assert.throws(() => query.parse('select(TTCSharp, Unknown)', headers), /Unknown column/);
});
