// Exercise the actual Shiny binding's missingness and restoration contract.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');

let binding;
const listeners = new Map();
let rangeValue = '50';
const range = {
  get value() { return rangeValue; },
  set value(value) { rangeValue = String(value); },
  attributes: {},
  setAttribute(name, value) { this.attributes[name] = String(value); }
};
const reading = { textContent: 'Unanswered' };
const attributes = { 'data-answered': 'false' };
const classes = new Set();
const element = {
  getAttribute(name) { return attributes[name]; },
  setAttribute(name, value) { attributes[name] = String(value); },
  querySelector(selector) {
    return selector === '.scenario-slider-control' ? range : reading;
  },
  classList: { toggle(name, enabled) { enabled ? classes.add(name) : classes.delete(name); } }
};
const wrapper = {
  on(events, selector, callback) {
    const handler = typeof selector === 'function' ? selector : callback;
    for (const event of events.split(' ')) listeners.set(event, handler);
  },
  off() { listeners.clear(); },
  trigger(event) { listeners.get(event)?.(); }
};
const context = {
  Shiny: {
    InputBinding: function () {},
    inputBindings: { register(value, name) {
      assert.equal(name, 'realise.scenarioSlider'); binding = value;
    } },
    addCustomMessageHandler() {}
  },
  window: { jQuery: () => wrapper }
};
vm.runInNewContext(fs.readFileSync(path.join(__dirname, '../../www/app.js'), 'utf8'), context);
assert.ok(binding, 'Scenario input binding registers');
binding.initialize(element);
assert.equal(binding.getValue(element), null, 'Neutral thumb does not imply an answer');
assert.equal(reading.textContent, 'Unanswered');
assert.ok(classes.has('is-unanswered'));
let updates = 0;
binding.subscribe(element, () => updates++);
binding.receiveMessage(element, { value: 0 });
assert.equal(binding.getValue(element), 0, 'Restored zero remains an answer');
assert.equal(reading.textContent, '0');
assert.equal(range.attributes['aria-valuetext'], '0');
binding.receiveMessage(element, { value: null });
assert.equal(binding.getValue(element), null, 'Restored null remains unanswered');
assert.equal(reading.textContent, 'Unanswered');
assert.equal(String(range.value), '50');
binding.receiveMessage(element, { value: 99 });
assert.equal(binding.getValue(element), 99);
assert.equal(reading.textContent, '99');
assert.equal(range.step, 'any', 'Historical off-grid answer is displayed exactly');
binding.receiveMessage(element, { value: 13 });
assert.equal(binding.getValue(element), 13, 'Restoration never rounds old answers');
assert.equal(range.value, '13');
listeners.get('keydown.realiseScenario')({ key: 'ArrowRight', preventDefault() {} });
assert.equal(binding.getValue(element), 15, 'Editing an old answer chooses the next multiple of five');
assert.equal(range.step, '5');
binding.receiveMessage(element, { value: 14 });
listeners.get('keydown.realiseScenario')({ key: 'ArrowLeft', preventDefault() {} });
assert.equal(binding.getValue(element), 10, 'Editing left chooses the preceding multiple of five');
listeners.get('click.realiseScenario')();
assert.equal(binding.getValue(element), null, 'Clear estimate returns missing');
assert.equal(reading.textContent, 'Unanswered');
range.value = '0';
listeners.get('input.realiseScenario')();
assert.equal(binding.getValue(element), 0, 'Deliberately selecting zero records zero');
range.value = '50';
listeners.get('pointerup.realiseScenario')();
assert.equal(binding.getValue(element), 50, 'Deliberately selecting midpoint records 50');
assert.equal(updates, 10, 'User and restoration changes notify Shiny');
binding.unsubscribe(element);
assert.equal(listeners.size, 0);
attributes['data-unit'] = 'percentage';
binding.receiveMessage(element, { value: 80 });
assert.equal(binding.getValue(element), 80, '80 remains a percentage on the 0–100 scale');
assert.equal(range.attributes['aria-valuetext'], '80 percent');
binding.receiveMessage(element, { value: 0 });
assert.equal(binding.getValue(element), 0, 'A zero percentage is an answered value');
assert.equal(range.attributes['aria-valuetext'], '0 percent');
binding.receiveMessage(element, { value: 80.25 });
assert.equal(binding.getValue(element), 80.25, 'Restored fractional percentage remains exact');
binding.receiveMessage(element, { value: null });
assert.equal(binding.getValue(element), null);
assert.equal(range.attributes['aria-valuetext'], 'Unanswered');
console.log('PASS: step-5 binding, missing/zero/clear, exact percentage restoration, percent units and deliberate editing');
