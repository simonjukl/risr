// Shared by review_refs() and review_values(). The function sendAction(), which
// sends a decision, is in the file of each app.

// Settings ---------------------------------------------------------------------

// They are in a cookie, because it does not depend on the port, which is different
// every time the app starts.
var settings = {layout: null, list: null, columns: {}, rows: {}, order: null};
try {
  var cookie = document.cookie.split('; ').find(x => x.startsWith('risr-review='));
  if (cookie) Object.assign(settings, JSON.parse(decodeURIComponent(cookie.split('=')[1])));
} catch (error) {}

function saveSettings() {
  document.cookie = 'risr-review=' + encodeURIComponent(JSON.stringify(settings)) +
    '; max-age=31536000; path=/; SameSite=Strict';
}

function currentLayout() {
  return settings.layout || document.querySelector('.layout').dataset.layout;
}

// Table ------------------------------------------------------------------------

// Shiny always sends records in columns. Cells are moved, not created again, so
// what is ticked or selected stays.
function arrangeTable() {
  var table = document.querySelector('table.records');
  var layout = currentLayout();
  document.querySelector('#layout-name').textContent = layout === 'rows' ? 'Columns' : 'Rows';
  if (!table) return;

  if ((table.dataset.layout || 'columns') !== layout) {
    table.querySelectorAll('.resizer').forEach(x => x.remove());
    var cells = Array.from(table.rows).map(row => Array.from(row.cells));
    var rows = cells[0].map(function(cell, j) {
      var row = document.createElement('tr');
      row.append(...cells.map(line => line[j]));
      return row;
    });
    table.tHead.replaceChildren(rows[0]);
    table.tBodies[0].replaceChildren(...rows.slice(1));
  }
  table.dataset.layout = layout;
  applyOrder(table);

  Array.from(table.rows[0].cells).forEach(function(cell) {
    if (!cell.querySelector('.resizer')) cell.append(columnResizer(cell));
  });
  setWidths(table);
}

// Widths of fields when records are in rows.
var fieldWidths = {
  item_type: 190, title: 240, creators: 150, date: 75, publication_title: 160,
  conference_name: 140, volume: 60, issue: 50, pages: 75, language: 70, doi: 130, pmid: 75,
  issn: 80, isbn: 105, databases: 90, abstract_note: 360, url: 180, tags: 220, other: 260
};

// Fields are remembered by their name, records by their order.
function columnKey(cell) {
  return cell.cellIndex === 0 ? 'header' : cell.dataset.field || String(cell.cellIndex);
}

function setWidths(table) {
  var layout = table.dataset.layout;
  var own = settings[layout];
  var keys = Array.from(table.rows[0].cells).map(columnKey);
  var widths = keys.map(function(key, j) {
    if (own[key]) return own[key];
    if (j === 0) return layout === 'rows' ? 95 : 105;
    return layout === 'rows' ? fieldWidths[key] || 120 : null;
  });

  // The free space belongs to the abstract, or to all records that have no width.
  var free = document.querySelector('#review').clientWidth - widths.reduce((a, b) => a + (b || 0), 0);
  var empty = widths.filter(x => x === null).length;
  widths = widths.map(function(width, j) {
    if (width === null) return Math.max(170, Math.floor(free / empty));
    return keys[j] === 'abstract_note' && !own[keys[j]] ? width + Math.max(0, free) : width;
  });

  var group = table.querySelector('colgroup') || document.createElement('colgroup');
  group.replaceChildren(...widths.map(function(width) {
    var column = document.createElement('col');
    column.style.width = width + 'px';
    return column;
  }));
  table.prepend(group);
  table.style.width = widths.reduce((a, b) => a + b, 0) + 'px';
}

// Order of fields --------------------------------------------------------------

// All fields, those that were not known when the order was saved follow the same
// field as in the default order.
function fullOrder(table) {
  var defaults = table.dataset.fields.split(',');
  var order = (settings.order || []).slice();
  defaults.forEach(function(field, i) {
    if (!order.includes(field)) order.splice(i === 0 ? 0 : order.indexOf(defaults[i - 1]) + 1, 0, field);
  });
  return order;
}

function applyOrder(table) {
  var order = fullOrder(table);
  var byOrder = (a, b) => order.indexOf(a) - order.indexOf(b);
  var now = Array.from(table.querySelectorAll('th.field')).map(x => x.dataset.field);
  var sorted = now.slice().sort(byOrder);
  if (now.join() === sorted.join()) return;
  var positions = sorted.map(field => now.indexOf(field));

  if (table.dataset.layout === 'rows') {
    Array.from(table.rows).forEach(function(row) {
      var cells = Array.from(row.cells);
      row.append(...positions.map(i => cells[i + 1]));
    });
  } else {
    var rows = Array.from(table.tBodies[0].rows);
    table.tBodies[0].append(...positions.map(i => rows[i]));
  }
}

// Move the field next to the one that is under the pointer.
function dragField(table, dragged, event) {
  var isRows = table.dataset.layout === 'rows';
  var pointer = isRows ? event.clientX : event.clientY;
  var headers = Array.from(table.querySelectorAll('th.field'));
  var from = headers.indexOf(dragged);
  var to = headers.findIndex(function(header) {
    var box = header.getBoundingClientRect();
    return pointer >= (isRows ? box.left : box.top) && pointer < (isRows ? box.right : box.bottom);
  });
  if (to === -1 || to === from) return;

  // Wait until the pointer is behind the middle, so that fields of different
  // sizes do not jump there and back.
  var box = headers[to].getBoundingClientRect();
  var middle = isRows ? (box.left + box.right) / 2 : (box.top + box.bottom) / 2;
  if (to > from ? pointer < middle : pointer > middle) return;

  var field = dragged.dataset.field;
  var order = fullOrder(table).filter(x => x !== field);
  order.splice(order.indexOf(headers[to].dataset.field) + (to > from ? 1 : 0), 0, field);
  settings.order = order;
  applyOrder(table);
  setWidths(table);
}

function scrollAtEdge(event) {
  var review = document.querySelector('#review');
  var box = review.getBoundingClientRect();
  if (event.clientY < box.top + 30) review.scrollTop -= 12;
  if (event.clientY > box.bottom - 30) review.scrollTop += 12;
  if (event.clientX < box.left + 30) review.scrollLeft -= 12;
  if (event.clientX > box.right - 30) review.scrollLeft += 12;
}

var draggedField = null;

document.addEventListener('pointerdown', function(event) {
  var header = event.target.closest('th.field');
  if (!header || event.button !== 0 || event.target.closest('.resizer')) return;
  draggedField = header;
  header.classList.add('dragged');
  event.preventDefault();
});

document.addEventListener('pointermove', function(event) {
  if (!draggedField) return;
  scrollAtEdge(event);
  dragField(draggedField.closest('table'), draggedField, event);
});

['pointerup', 'pointercancel'].forEach(name => document.addEventListener(name, function() {
  if (!draggedField) return;
  draggedField.classList.remove('dragged');
  draggedField = null;
  saveSettings();
}));

document.addEventListener('dblclick', function(event) {
  if (!event.target.closest('th.field') || event.target.closest('.resizer')) return;
  settings.order = null;
  saveSettings();
  var table = document.querySelector('table.records');
  applyOrder(table);
  setWidths(table);
});

// Resizing ---------------------------------------------------------------------

// `getWidth` returns the width now, `setWidth` changes it, null means the default.
function makeResizer(element, label, getWidth, setWidth) {
  var start = null;
  element.className = 'resizer';
  element.title = 'Drag to change the width, double-click to reset it';
  element.tabIndex = 0;
  element.setAttribute('role', 'separator');
  element.setAttribute('aria-orientation', 'vertical');
  element.setAttribute('aria-label', label);

  var change = width => setWidth(Math.max(40, Math.round(width)));
  element.addEventListener('pointerdown', function(event) {
    start = {x: event.clientX, width: getWidth()};
    element.setPointerCapture(event.pointerId);
    element.classList.add('active');
    event.preventDefault();
  });
  element.addEventListener('pointermove', function(event) {
    if (start) change(start.width + event.clientX - start.x);
  });
  ['pointerup', 'pointercancel'].forEach(name => element.addEventListener(name, function() {
    start = null;
    element.classList.remove('active');
    saveSettings();
  }));
  element.addEventListener('dblclick', function() {
    setWidth(null);
    saveSettings();
  });
  element.addEventListener('keydown', function(event) {
    var step = {ArrowLeft: -20, ArrowRight: 20}[event.key];
    if (!step) return;
    change(getWidth() + step);
    saveSettings();
    event.preventDefault();
  });
  return element;
}

function columnResizer(cell) {
  return makeResizer(
    document.createElement('div'), 'Width of the column', () => cell.offsetWidth,
    function(width) {
      var table = cell.closest('table');
      settings[table.dataset.layout][columnKey(cell)] = width;
      setWidths(table);
    }
  );
}

function setListWidth(width) {
  settings.list = width;
  var layout = document.querySelector('.layout');
  if (width) {
    layout.style.setProperty('--list-width', Math.min(width, window.innerWidth * 0.6) + 'px');
  } else {
    layout.style.removeProperty('--list-width');
  }
}

// Events -----------------------------------------------------------------------

function toggleLayout() {
  settings.layout = currentLayout() === 'rows' ? 'columns' : 'rows';
  saveSettings();
  arrangeTable();
}

document.addEventListener('click', function(event) {
  var button = event.target.closest('button');
  if (!button) return;
  if (button.matches('.action')) sendAction(button.dataset.action);
  if (button.matches('.toggle')) toggleLayout();
  if (button.matches('.jump')) {
    Shiny.setInputValue('action', {type: 'jump', group: button.value}, {priority: 'event'});
  }
  // The keys would otherwise press the button again.
  if (button.matches('.action, .toggle, .jump')) button.blur();
});

function isShortcut(event) {
  if (event.target.closest('textarea, select')) return false;
  return !(event.ctrlKey || event.metaKey || event.altKey || event.repeat);
}

document.addEventListener('keydown', function(event) {
  if (isShortcut(event) && event.key === 'l') toggleLayout();
});

$(function() {
  setListWidth(settings.list);
  makeResizer(
    document.querySelector('.layout > .resizer'), 'Width of the list',
    () => document.querySelector('nav').offsetWidth, setListWidth
  );

  // A new table is arranged before it is shown.
  var review = document.querySelector('#review');
  new MutationObserver(function() {
    arrangeTable();
    review.scrollTop = 0;
  }).observe(review, {childList: true});
  new ResizeObserver(function() {
    var table = document.querySelector('table.records');
    if (table && table.dataset.layout) setWidths(table);
  }).observe(document.querySelector('main'));

  Shiny.addCustomMessageHandler('sidebar', function(state) {
    document.querySelectorAll('button.jump').forEach(function(item) {
      var number = Number(item.value);
      item.classList.toggle('decided', state.decided.includes(number));
      item.dataset.result = state.results[number - 1] || '';
      if (number === state.group) {
        item.setAttribute('aria-current', 'true');
        item.scrollIntoView({block: 'nearest'});
      } else {
        item.removeAttribute('aria-current');
      }
    });
  });
});
