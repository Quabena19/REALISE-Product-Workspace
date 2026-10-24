// Exercise the actual bounded binding independently of the existing percentile binding.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');

const bindings = new Map();
const listeners = new Map();
const jquery = element => ({
  on(events, selector, callback) {
    const handler = typeof selector === 'function' ? selector : callback;
    const selected = typeof selector === 'string' ? selector : '';
    const registered = listeners.get(element) || new Map();
    events.split(' ').forEach(event => registered.set(event + '|' + selected, handler));
    listeners.set(element, registered);
  },
  off(namespace) {
    for (const key of listeners.get(element).keys()) if (key.includes(namespace)) listeners.get(element).delete(key);
  },
  trigger(event) { listeners.get(element)?.get(event + '|')?.(); }
});
vm.runInNewContext(fs.readFileSync(path.join(__dirname, '../../www/app.js'), 'utf8'), {
  Shiny: {
    InputBinding: function () {},
    inputBindings: { register(binding, name) { bindings.set(name, binding); } },
    addCustomMessageHandler() {}
  },
  window: { jQuery: jquery }
});
assert.ok(bindings.has('realise.scenarioSlider'), 'Existing percentile binding still registers separately');
const binding = bindings.get('realise.boundedScenario');
assert.ok(binding, 'Bounded binding registers');
const unanswered = { type: 'unanswered', value: null, category: null };
const numeric = value => ({ type: 'numeric', value, category: null });
const category = value => ({ type: 'category', value: null, category: value });
const response = element => JSON.parse(JSON.stringify(binding.getValue(element)));

function makeElement(question, scenario, { max, unit, categories, zero = false, prefix = '' }) {
  const attributes = { 'data-response-type': 'unanswered', 'data-response-value': '', 'data-response-category': '',
    'data-unit': unit, 'data-display-prefix': prefix };
  const classes = new Set();
  let thumb = String(Math.round((1 + max) / 2));
  const range = {
    min: '1', max: String(max), step: '1', attributes: {},
    get value() { return thumb; }, set value(value) { thumb = String(value); },
    setAttribute(name, value) { this.attributes[name] = String(value); }
  };
  const options = Object.entries(categories).map(([key, label]) => ({ checked: false,
    getAttribute(name) { return ({ 'data-category': key, 'data-label': label })[name] ?? null; } }));
  if (zero) options.unshift({ checked: false, getAttribute(name) { return name === 'data-numeric-value' ? '0' : null; } });
  const reading = { textContent: 'Unanswered' };
  const element = {
    id: 'p1_' + question + '_' + scenario, range, options, reading, classes,
    getAttribute(name) { return attributes[name] ?? null; },
    setAttribute(name, value) { attributes[name] = String(value); },
    querySelector(selector) { return selector === '.bounded-scenario-control' ? range : reading; },
    querySelectorAll(selector) { assert.equal(selector, '.bounded-scenario-option'); return options; },
    classList: { toggle(name, enabled) { enabled ? classes.add(name) : classes.delete(name); } }
  };
  binding.initialize(element);
  element.updates = 0;
  binding.subscribe(element, () => element.updates++);
  return element;
}
function emit(element, event, selector, target) {
  const handler = listeners.get(element).get(event + '.realiseBounded|' + selector);
  assert.equal(typeof handler, 'function');
  handler.call(target);
}
function selectNumber(element, value) {
  element.range.value = value;
  emit(element, 'input', '.bounded-scenario-control');
}
function selectOption(element, option, checked = true) {
  option.checked = checked;
  emit(element, 'change', '.bounded-scenario-option', option);
}
const questions = {
  art_free_control_length: { max: 20, unit: 'years', categories: { less_than_1: 'Less than 1 year', more_than_20: 'More than 20 years' } },
  treatment_duration: { max: 12, unit: 'months', categories: { below_1_month: '<1 month', above_12_months: '>12 months' } },
  followup_frequency: { max: 12, unit: 'months', prefix: 'Every ', categories: { more_than_12: 'More than 12 months' } },
  inpatient_admissions: { max: 10, unit: 'admissions', zero: true, categories: { more_than_10: 'More than 10' } },
  outpatient_visits: { max: 10, unit: 'visits', zero: true, categories: { more_than_10: 'More than 10' } }
};
for (const [question, config] of Object.entries(questions)) {
  const controls = ['pessimistic', 'realistic', 'optimistic'].map(scenario => makeElement(question, scenario, config));
  controls.forEach(element => {
    assert.deepEqual(response(element), unanswered, 'Initial thumb does not imply an answer');
    assert.equal(element.reading.textContent, 'Unanswered');
    assert.ok(element.classes.has('is-unanswered'));
    assert.equal(element.range.attributes['aria-valuetext'], 'Unanswered');
    assert.equal(element.range.min, '1');
    assert.equal(element.range.max, String(config.max));
    assert.equal(element.range.step, '1');
    assert.ok(element.options.every(option => !option.checked));
  });
  controls.forEach((element, index) => selectNumber(element, index + 1));
  assert.deepEqual(controls.map(response), [numeric(1), numeric(2), numeric(3)], 'Scenarios remain independent');
  if (question === 'treatment_duration') {
    const [pessimistic, realistic, optimistic] = controls;
    const [below, above] = pessimistic.options;
    selectOption(pessimistic, below);
    assert.deepEqual(controls.map(response), [category('below_1_month'), numeric(2), numeric(3)],
      'Duration category overrides only its own numeric estimate');
    selectOption(pessimistic, above);
    assert.ok(!below.checked && above.checked, 'Above twelve months clears below one month');
    assert.deepEqual(response(pessimistic), category('above_12_months'));
    selectOption(pessimistic, below);
    assert.ok(below.checked && !above.checked, 'Below one month clears above twelve months');
    selectOption(realistic, realistic.options[1]);
    selectNumber(optimistic, 12);
    assert.deepEqual(controls.map(response), [category('below_1_month'), category('above_12_months'), numeric(12)],
      'All three duration estimates retain independent response categories');
    selectNumber(pessimistic, 1);
    assert.ok(pessimistic.options.every(option => !option.checked), 'Duration lower endpoint clears category');
    assert.deepEqual(controls.map(response), [numeric(1), category('above_12_months'), numeric(12)]);
    binding.receiveMessage(pessimistic, { value: category('above_12_months') });
    binding.receiveMessage(realistic, { value: unanswered });
    binding.receiveMessage(optimistic, { value: category('below_1_month') });
    assert.deepEqual(controls.map(response), [category('above_12_months'), unanswered, category('below_1_month')],
      'Restoring different duration categories leaves every estimate independent');
    assert.ok(pessimistic.options[1].checked && optimistic.options[0].checked);
    assert.ok(realistic.options.every(option => !option.checked));
    selectNumber(optimistic, 12);
    assert.ok(optimistic.options.every(option => !option.checked), 'Duration upper endpoint clears category');
    assert.deepEqual(controls.map(response), [category('above_12_months'), unanswered, numeric(12)]);
  }
  controls.forEach(element => {
    for (let value = 1; value <= config.max; value++) {
      selectNumber(element, value);
      assert.deepEqual(response(element), numeric(value), 'Every in-range whole number is selectable');
    }
    for (const [key, label] of Object.entries(config.categories)) {
      const option = element.options.find(item => item.getAttribute('data-category') === key);
      selectOption(element, option);
      assert.deepEqual(response(element), category(key));
      assert.equal(element.reading.textContent, label);
      assert.equal(element.options.filter(item => item.checked).length, 1, 'Options are mutually exclusive');
      selectOption(element, option, false);
      assert.deepEqual(response(element), unanswered, 'Unchecking the selected category does not select a boundary');
      selectOption(element, option);
      selectNumber(element, 1);
      assert.deepEqual(response(element), numeric(1), 'Slider interaction clears categories');
      assert.ok(element.options.every(item => !item.checked));
      binding.receiveMessage(element, { value: category(key) });
      assert.deepEqual(response(element), category(key), 'Category restores exactly');
      assert.ok(option.checked);
    }
    if (config.zero) {
      const zero = element.options.find(option => option.getAttribute('data-numeric-value') === '0');
      selectOption(element, zero);
      assert.deepEqual(response(element), numeric(0), 'Explicit zero is numeric and answered');
      assert.ok(zero.checked);
      selectOption(element, zero, false);
      assert.deepEqual(response(element), unanswered, 'Unchecking zero returns unanswered');
      binding.receiveMessage(element, { value: numeric(0) });
      assert.deepEqual(response(element), numeric(0), 'Zero restores without being replaced by one');
      assert.ok(zero.checked);
      selectNumber(element, 5);
      assert.ok(!zero.checked, 'Selecting a numeric value clears zero');
      selectOption(element, zero);
      const high = element.options.find(option => option.getAttribute('data-category') === 'more_than_10');
      selectOption(element, high);
      assert.ok(!zero.checked && high.checked, 'Category clears zero');
      selectOption(element, zero);
      assert.ok(zero.checked && !high.checked, 'Zero clears category');
    } else {
      binding.receiveMessage(element, { value: numeric(0) });
      assert.deepEqual(response(element), unanswered, 'Zero is rejected for duration and follow-up');
    }
    binding.receiveMessage(element, { value: numeric(config.max) });
    assert.deepEqual(response(element), numeric(config.max), 'Upper bound restores exactly');
    assert.equal(element.range.value, String(config.max));
    binding.receiveMessage(element, { value: numeric(1) });
    assert.deepEqual(response(element), numeric(1), 'Lower bound restores exactly');
    emit(element, 'click', '.bounded-scenario-clear');
    assert.deepEqual(response(element), unanswered, 'Clear response clears numeric and option answers');
    assert.ok(element.options.every(option => !option.checked));
    for (const malformed of [null, 5, '5', [], {}, numeric(config.max + 1), numeric(-1), numeric(1.5),
      numeric(NaN), numeric(Infinity), { type: 'numeric', value: '5', category: null },
      { type: 'numeric', value: 1, category: 'more_than_10' }, { type: 'numeric', value: 5 },
      { type: 'category', category: Object.keys(config.categories)[0] },
      { ...numeric(5), unexpected: true }, { ...category(Object.keys(config.categories)[0]), unexpected: true },
      category('unknown'), category(null),
      { type: 'category', value: 1, category: Object.keys(config.categories)[0] }]) {
      binding.receiveMessage(element, { value: malformed });
      assert.deepEqual(response(element), unanswered, 'Invalid restoration does not silently create an answer');
    }
    binding.receiveMessage(element, { value: unanswered });
    assert.deepEqual(response(element), unanswered, 'Unanswered restores exactly');
    assert.ok(element.updates > 0, 'Interactions and restoration notify Shiny');
    binding.unsubscribe(element);
    assert.equal(listeners.get(element).size, 0, 'Unsubscribe removes this binding listeners');
  });
}
console.log('PASS: bounded controls, all fifteen independent scenarios, integer ranges, exclusive categories/zero, clear, exact valid restore and invalid-state rejection');
