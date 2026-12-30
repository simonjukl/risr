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

// A copy that was not changed is not an own value. A copy that was deleted means
// that the field should be empty, see remove_mark in R.
function ownValues() {
  var own = {};
  document.querySelectorAll('.own').forEach(function(input) {
    var value = input.value.trim();
    if (input.matches('[data-removed]')) own[input.name] = '<remove>';
    else if (value && value !== input.dataset.copied) own[input.name] = value;
  });
  return own;
}

function clearOwn(inputs) {
  inputs.forEach(function(input) {
    input.value = '';
    delete input.dataset.copied;
    delete input.dataset.kept;
    input.removeAttribute('data-removed');
  });
  markReplaced();
}

// Values from databases are dimmed when an own value is used instead, and crossed
// out when none should be used.
function markReplaced() {
  var own = ownValues();
  document.querySelectorAll('.text').forEach(function(text) {
    var cell = text.closest('td');
    cell.classList.toggle('replaced', text.dataset.field in own);
    cell.classList.toggle('removed', own[text.dataset.field] === '<remove>');
  });
  document.querySelectorAll('textarea.own').forEach(function(input) {
    var removed = input.matches('[data-removed]');
    input.placeholder = removed ? 'removed' : 'edit';
    input.title = input.name === 'creators' ? 'One name per line. Ctrl + Enter saves the article.' : '';
    // For browsers that cannot fit the field to its text.
    input.rows = input.value.split('\n').length;
    var button = input.parentNode.querySelector('.remove');
    if (!button) return;
    button.setAttribute('aria-pressed', removed);
    button.title = removed ? 'Take the value back' : 'Remove the value from the article';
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

// The bin next to a field. An own value is kept for the case that it is switched off.
function toggleRemoved(input) {
  if (input.toggleAttribute('data-removed')) {
    input.dataset.kept = input.value;
    input.value = '';
  } else {
    input.value = input.dataset.kept || '';
    delete input.dataset.kept;
  }
  markReplaced();
}

document.addEventListener('focusin', function(event) {
  var input = event.target;
  if (!input.matches('textarea.own:not([data-removed])') || input.value) return;
  input.value = input.dataset.copied = selectedText(input.name);
  input.rows = input.value.split('\n').length;
});

document.addEventListener('focusout', function(event) {
  var input = event.target;
  if (!input.matches('textarea.own')) return;
  if (!input.value.trim() || input.value.trim() === input.dataset.copied) input.value = '';
  delete input.dataset.copied;
  markReplaced();
});

document.addEventListener('input', function(event) {
  if (event.target.matches('textarea.own')) {
    event.target.toggleAttribute(
      'data-removed', !event.target.value.trim() && selectedText(event.target.name) !== ''
    );
  }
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
  var bin = event.target.closest('button.remove');
  if (bin) { toggleRemoved(bin.parentNode.querySelector('.own')); bin.blur(); }
});

document.addEventListener('keydown', function(event) {
  // Enter on a button, a link or a list does what it always does. Creators are on
  // separate lines, so it starts a new one there.
  var newLine = event.target.matches('.own[name="creators"]') && !event.ctrlKey && !event.metaKey;
  if (event.key === 'Enter' && !event.repeat && !newLine && !event.target.closest('button, a, select')) {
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
