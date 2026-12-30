// One event carries the action and the selected values, so that they always
// belong to the article on the screen.
function sendAction(type) {
  var picks = {};
  document.querySelectorAll('.value:checked').forEach(x => picks[x.name] = x.value);
  Shiny.setInputValue('action', {type: type, picks: picks}, {priority: 'event'});
}

function selectRecord(number) {
  document.querySelectorAll('.value[value="' + number + '"]').forEach(x => x.checked = true);
}

document.addEventListener('click', function(event) {
  var button = event.target.closest('button.whole');
  if (button) { selectRecord(button.value); button.blur(); }
});

document.addEventListener('keydown', function(event) {
  if (!isShortcut(event)) return;
  // Enter on a button or a link does what it always does.
  if (event.key === 'Enter' && !event.target.closest('button, a')) sendAction('use');
  var keys = {b: 'back', k: 'skip'};
  if (keys[event.key]) sendAction(keys[event.key]);
  if (/^[1-9]$/.test(event.key)) selectRecord(event.key);
});
