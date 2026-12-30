// One event carries the action and all values, so that they always belong to the
// article on the screen.
function sendAction(type) {
  var picks = {};
  document.querySelectorAll('.value:checked').forEach(x => picks[x.name] = x.value);
  Shiny.setInputValue(
    'action', {type: type, picks: picks, own: ownValues()}, {priority: 'event'}
  );
}

// Own values -------------------------------------------------------------------

// The value from a database that is used unless the user writes another one.
function selectedValue(field) {
  var radio = document.querySelector('.value[name="' + field + '"]:checked');
  return radio ? radio.parentNode.querySelector('.text') :
    document.querySelector('.text[data-field="' + field + '"]');
}

// The text that is copied when the user starts to write.
function selectedText(field) {
  var value = selectedValue(field);
  return value ? value.textContent.trim() : '';
}

// A copy that was not changed is not an own value.
function ownValues() {
  var own = {};
  document.querySelectorAll('.own').forEach(function(input) {
    var value = input.value.trim();
    if (value && value !== input.dataset.copied) own[input.name] = value;
  });
  return own;
}

function clearOwn(inputs) {
  inputs.forEach(function(input) {
    input.value = '';
    delete input.dataset.copied;
  });
  markReplaced();
}

// Values from databases are dimmed when an own value is used instead.
function markReplaced() {
  var own = ownValues();
  document.querySelectorAll('.text').forEach(function(text) {
    text.closest('td').classList.toggle('replaced', text.dataset.field in own);
  });
  markUnfit();
}

// Fields that the chosen type does not have in Zotero are dimmed. They stay where
// they are and can still be chosen, because their values are not lost.
function markUnfit() {
  var select = document.querySelector('select.own[name="item_type"]');
  var value = selectedValue('item_type');
  var type = select && select.value || value && value.dataset.type;
  var label = select && select.value ? select.selectedOptions[0].text : selectedText('item_type');

  document.querySelectorAll('th.field[data-types]').forEach(function(header) {
    var unfit = Boolean(type) && !header.dataset.types.split(' ').includes(type);
    fieldCells(header).forEach(cell => cell.classList.toggle('unfit', unfit));
    header.title = (unfit ? 'Zotero has no such field for ' + label.split(' (')[0] +
      '. Its value is kept in the table and in written files.\n' : '') + 'Drag to change the order';
  });
}

// The name of a field and all its values, in both layouts.
function fieldCells(header) {
  if (!header.closest('thead')) return Array.from(header.parentNode.cells);
  return Array.from(header.closest('table').rows).map(row => row.cells[header.cellIndex]);
}

document.addEventListener('focusin', function(event) {
  var input = event.target;
  if (!input.matches('textarea.own') || input.value) return;
  input.value = input.dataset.copied = selectedText(input.name);
});

document.addEventListener('focusout', function(event) {
  var input = event.target;
  if (!input.matches('textarea.own')) return;
  if (input.value.trim() === input.dataset.copied) input.value = '';
  delete input.dataset.copied;
  markReplaced();
});

document.addEventListener('input', function(event) {
  if (event.target.matches('.own')) markReplaced();
  // A click on a value from a database means that it should be used.
  if (event.target.matches('.value')) {
    clearOwn(document.querySelectorAll('.own[name="' + event.target.name + '"]'));
  }
});

$(function() {
  new MutationObserver(markReplaced)
    .observe(document.querySelector('#review'), {childList: true});
});

// Whole records and keys ---------------------------------------------------------

function selectRecord(number) {
  document.querySelectorAll('.value[value="' + number + '"]').forEach(x => x.checked = true);
  clearOwn(document.querySelectorAll('.own'));
}

document.addEventListener('click', function(event) {
  var button = event.target.closest('button.whole');
  if (button) { selectRecord(button.value); button.blur(); }
});

document.addEventListener('keydown', function(event) {
  // Enter on a button, a link or a list does what it always does.
  if (event.key === 'Enter' && !event.repeat && !event.target.closest('button, a, select')) {
    event.preventDefault();
    sendAction('use');
  }
  if (event.key === 'Escape' && event.target.matches('.own')) {
    clearOwn([event.target]);
    event.target.blur();
  }
  if (!isShortcut(event)) return;
  var keys = {b: 'back', k: 'skip'};
  if (keys[event.key]) sendAction(keys[event.key]);
  if (/^[1-9]$/.test(event.key)) selectRecord(event.key);
});
