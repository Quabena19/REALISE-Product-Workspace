// Execute the actual capture handler before Shiny reads eligibility groups.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');
let onChange;
vm.runInNewContext(fs.readFileSync(path.join(__dirname, '../../www/app.js'), 'utf8'), {
  Shiny: { InputBinding: function () {}, inputBindings: { register() {} }, addCustomMessageHandler() {} },
  window: {},
  document: { addEventListener(type, callback, capture) {
    assert.equal(type, 'change');
    assert.equal(capture, true, 'Exclusivity runs before bubbling Shiny listeners');
    onChange = callback;
  } }
});
assert.equal(typeof onChange, 'function');
function group(values) {
  const inputs = values.map(value => ({ value, checked: false, matches: () => true }));
  const wrapper = { querySelectorAll: () => inputs };
  inputs.forEach(input => { input.closest = () => wrapper; });
  return inputs;
}
for (const values of [['minors', 'adult_18_65', 'over_65', 'uncertain'], ['suppressed', 'unsuppressed', 'uncertain']]) {
  const choices = group(values);
  const uncertain = choices.at(-1);
  choices[0].checked = true;
  choices[1].checked = true;
  onChange({ target: choices[1] });
  assert.ok(choices[0].checked && choices[1].checked, 'Multiple eligible categories remain selected');
  uncertain.checked = true;
  onChange({ target: uncertain });
  assert.ok(uncertain.checked);
  assert.ok(choices.slice(0, -1).every(input => !input.checked), 'Uncertain clears all categories');
  choices[0].checked = true;
  onChange({ target: choices[0] });
  assert.ok(!uncertain.checked, 'An eligible category clears Uncertain');
  choices[0].checked = false;
  onChange({ target: choices[0] });
  assert.ok(choices.every(input => !input.checked), 'Unanswered is not automatically Uncertain');
}
const unrelated = { checked: true, value: 'other', matches: () => true, closest: () => null };
onChange({ target: unrelated });
assert.ok(unrelated.checked, 'Other multiselect questions remain unchanged');
console.log('PASS: eligibility multiselect, exclusive Uncertain, unanswered and unaffected controls');
