// One event carries the action and the ticked articles, so that they always
// belong to the group on the screen.
function sendAction(type) {
  var rows = Array.from(document.querySelectorAll('.pick:checked')).map(x => x.value);
  Shiny.setInputValue('action', {type: type, rows: rows}, {priority: 'event'});
}

document.addEventListener('keydown', function(event) {
  if (!isShortcut(event)) return;
  var keys = {s: 'same', d: 'different', n: 'unknown', b: 'back', k: 'skip'};
  if (keys[event.key]) sendAction(keys[event.key]);
  if (/^[1-9]$/.test(event.key)) {
    var box = document.querySelector('.pick[value="' + event.key + '"]');
    if (box) box.checked = !box.checked;
  }
});
