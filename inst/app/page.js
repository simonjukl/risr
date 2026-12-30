// Shared by review_refs() and review_values(). The function sendAction(), which
// sends a decision, is in the file of each app.

// Settings ---------------------------------------------------------------------

// They are kept when the page is reloaded.
var settings = {layout: null, list: null, columns: {}, rows: {}};
try {
  Object.assign(settings, JSON.parse(localStorage.getItem('risr-review')));
} catch (error) {}

function saveSettings() {
  try {
    localStorage.setItem('risr-review', JSON.stringify(settings));
  } catch (error) {}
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

  Array.from(table.rows[0].cells).forEach(function(cell, j) {
    if (!cell.querySelector('.resizer')) cell.append(columnResizer(j));
  });
  setWidths(table);
}

// Widths of fields when records are in rows.
var fieldWidths = {
  Title: 240, Author: 100, Authors: 150, Date: 75, Publication: 160, Conference: 140,
  Series: 120, Volume: 60, Issue: 50, Pages: 75, Publisher: 120, Type: 190, Language: 70,
  DOI: 130, PMID: 75, ISSN: 80, ISBN: 105, Databases: 90, Abstract: 360
};

// Fields are remembered by their name, records by their order.
function columnKey(table, j) {
  var name = table.rows[0].cells[j].textContent;
  if (j === 0) return 'header';
  return table.dataset.layout === 'rows' || name === 'Your value' ? name : String(j);
}

function setWidths(table) {
  var layout = table.dataset.layout;
  var own = settings[layout];
  var n = table.rows[0].cells.length;
  var keys = Array.from({length: n}, (_, j) => columnKey(table, j));
  var widths = keys.map(function(key, j) {
    if (own[key]) return own[key];
    if (j === 0) return layout === 'rows' ? 95 : 85;
    return layout === 'rows' ? fieldWidths[key] || 120 : null;
  });

  // The free space belongs to the abstract, or to all records that have no width.
  var free = document.querySelector('#review').clientWidth - widths.reduce((a, b) => a + (b || 0), 0);
  var empty = widths.filter(x => x === null).length;
  widths = widths.map(function(width, j) {
    if (width === null) return Math.max(170, Math.floor(free / empty));
    return keys[j] === 'Abstract' && !own.Abstract ? width + Math.max(0, free) : width;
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

function columnResizer(j) {
  var table = () => document.querySelector('table.records');
  return makeResizer(
    document.createElement('div'), 'Width of the column',
    () => table().rows[0].cells[j].offsetWidth,
    function(width) {
      settings[table().dataset.layout][columnKey(table(), j)] = width;
      setWidths(table());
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
  new MutationObserver(arrangeTable).observe(review, {childList: true});
  new ResizeObserver(function() {
    var table = document.querySelector('table.records');
    if (table && table.dataset.layout) setWidths(table);
  }).observe(document.querySelector('main'));

  Shiny.addCustomMessageHandler('sidebar', function(state) {
    document.querySelectorAll('button.jump').forEach(function(item) {
      var number = Number(item.value);
      item.classList.toggle('decided', state.decided.includes(number));
      if (number === state.group) {
        item.setAttribute('aria-current', 'true');
        item.scrollIntoView({block: 'nearest'});
      } else {
        item.removeAttribute('aria-current');
      }
    });
  });
});
