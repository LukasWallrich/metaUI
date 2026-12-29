// metaUI app behaviour. Copied into each generated app's www/ folder; edit freely.
// Slider grid labels can still collide in narrow sidebars or after uploads change a
// slider's range. Hide any label that would overlap a neighbour, keeping both ends.
(function () {
  function declutter() {
    // The chosen range is written beside the filter name; the scale ends stay under the track.
    document.documentElement.classList.add('metaui-js');
    // Selectize types into its own box, which the input's <label for> does not reach;
    // give that box the label's name, and the file input's text box one of its own.
    document.querySelectorAll('.shiny-input-container .selectize-control').forEach(function (control) {
      var box = control.querySelector('.selectize-input input');
      var label = control.closest('.shiny-input-container').querySelector('.control-label');
      if (box && label && !box.hasAttribute('aria-label')) {
        // The name leaves out a filter's help button ("?").
        var copy = label.cloneNode(true);
        copy.querySelectorAll('.metaui-range, .metaui-filter-help').forEach(function (el) { el.remove(); });
        box.setAttribute('aria-label', copy.textContent.replace(/\s+/g, ' ').trim());
      }
    });
    document.querySelectorAll('.shiny-input-container input[type="text"][readonly]').forEach(function (box) {
      if (!box.hasAttribute('aria-label')) box.setAttribute('aria-label', 'Selected file');
    });
    document.querySelectorAll('.irs').forEach(function (slider) {
      // Negative values get a true minus sign, as elsewhere in the app.
      slider.querySelectorAll('.irs-grid-text, .irs-min, .irs-max, .irs-from, .irs-to, .irs-single').forEach(function (el) {
        if (el.textContent.indexOf('-') >= 0) el.textContent = el.textContent.replace(/-/g, '\u2212');
      });
      var from = slider.querySelector('.irs-from'), to = slider.querySelector('.irs-to');
      var container = slider.closest('.shiny-input-container');
      var label = container && container.querySelector('.control-label');
      if (!from || !to || !label) return;
      // The range is a button: pressed, it turns into two boxes for typing exact ends.
      var range = label.querySelector('.metaui-range');
      if (!range) {
        range = document.createElement('button'); range.type = 'button'; range.className = 'metaui-range';
        label.appendChild(range);
      }
      if (range.tagName !== 'BUTTON') return; // being edited
      var text = from.textContent + ' to ' + to.textContent;
      if (range.textContent !== text) {
        range.textContent = text;
        // The filter's name comes first, so that the button makes sense on its own.
        var name = label.firstChild && label.firstChild.nodeType === 3 ? label.firstChild.textContent.trim() : '';
        range.setAttribute('aria-label', (name ? name + ': ' : '') + text + '. Type exact values');
      }
    });
    document.querySelectorAll('.irs').forEach(function (slider) {
      var labels = Array.prototype.slice.call(slider.querySelectorAll(':scope > .irs-grid > .irs-grid-text'));
      if (labels.length < 3) return;
      labels.forEach(function (label) { label.style.visibility = ''; });
      var boxes = labels.map(function (label) { return label.getBoundingClientRect(); });
      if (!boxes[0].width) return; // not rendered yet (hidden)
      var gap = 4, last = labels.length - 1;
      // Keep every k-th label (plus the last) for the smallest k without collisions,
      // so the remaining scale stays evenly spaced.
      for (var k = 1; k <= last; k++) {
        var keep = [];
        for (var i = 0; i < last; i += k) keep.push(i);
        if (keep[keep.length - 1] !== last) {
          if (boxes[last].left < boxes[keep[keep.length - 1]].right + gap) keep.pop();
          keep.push(last);
        }
        var fits = keep.every(function (index, j) {
          return j === 0 || boxes[index].left >= boxes[keep[j - 1]].right + gap;
        });
        if (fits) {
          labels.forEach(function (label, index) {
            if (keep.indexOf(index) < 0) label.style.visibility = 'hidden';
          });
          return;
        }
      }
    });
  }
  var timer;
  function schedule() { clearTimeout(timer); timer = setTimeout(declutter, 60); }
  $(document).on('click', 'button.metaui-range', function (event) {
    event.preventDefault(); event.stopPropagation();
    var button = this, container = button.closest('.shiny-input-container');
    var input = container && container.querySelector('.js-range-slider');
    var slider = input && $(input).data('ionRangeSlider');
    if (!slider) return;
    var o = slider.options, name = (container.querySelector('.control-label').firstChild || {}).textContent || '';
    function box(value, end) {
      var field = document.createElement('input');
      field.type = 'number'; field.inputMode = 'decimal'; field.className = 'metaui-range-box';
      field.min = o.min; field.max = o.max; field.step = o.step || 'any'; field.value = value;
      field.setAttribute('aria-label', name.trim() + ', ' + end);
      return field;
    }
    var a = box(slider.result.from, 'from'), b = box(slider.result.to, 'to');
    var boxes = document.createElement('span'); boxes.className = 'metaui-range metaui-range-boxes';
    boxes.append(a, ' to ', b);
    button.replaceWith(boxes);
    a.focus(); a.select();
    var done = false;
    function finish(apply) {
      if (done) return; done = true;
      var f = parseFloat(a.value), t = parseFloat(b.value);
      if (apply && isFinite(f) && isFinite(t)) {
        if (f > t) { var x = f; f = t; t = x; }
        f = Math.min(o.max, Math.max(o.min, f)); t = Math.min(o.max, Math.max(o.min, t));
        slider.update({ from: f, to: t });
        $(input).trigger('change');
      }
      boxes.replaceWith(button);
      schedule();
      button.focus();
    }
    boxes.addEventListener('keydown', function (e) {
      if (e.key === 'Enter') { e.preventDefault(); finish(true); }
      else if (e.key === 'Escape') { e.preventDefault(); finish(false); }
    });
    boxes.addEventListener('focusout', function (e) { if (!boxes.contains(e.relatedTarget)) finish(true); });
    // A press inside the label must not move focus to the slider.
    boxes.addEventListener('click', function (e) { e.preventDefault(); e.stopPropagation(); });
  });
  window.addEventListener('resize', schedule);
  document.addEventListener('DOMContentLoaded', function () {
    new MutationObserver(function (mutations) {
      for (var i = 0; i < mutations.length; i++) {
        var target = mutations[i].target;
        if (target.closest && target.closest('.irs, .shiny-input-container')) { schedule(); return; }
      }
    }).observe(document.body, { childList: true, subtree: true });
    schedule();
  });
})();

/* Wide screens: the filters stay in view down long tabs, in the height left under the header. */
(function () {
  function fit() {
    var form = document.querySelector('form.well');
    if (!form || !form.parentElement) return;
    var top = Math.max(0, form.parentElement.getBoundingClientRect().top);
    form.style.setProperty('--metaui-sidebar-height', (window.innerHeight - top) + 'px');
  }
  window.addEventListener('scroll', fit, { passive: true });
  window.addEventListener('resize', fit);
  document.addEventListener('DOMContentLoaded', fit);
})();

/* Expandable author-written filter help; independent of Bootstrap version. */
(function ($) {
  'use strict';
  function closeHelp(button) {
    button.setAttribute('aria-expanded', 'false');
    var panel = document.getElementById(button.getAttribute('aria-controls'));
    if (panel) panel.hidden = true;
  }
  $(document).on('click', '.metaui-filter-help', function (event) {
    event.preventDefault();
    var panel = document.getElementById(this.getAttribute('aria-controls'));
    if (!panel) return;
    var expanded = this.getAttribute('aria-expanded') === 'true';
    this.setAttribute('aria-expanded', String(!expanded));
    panel.hidden = expanded;
  });
  $(document).on('keydown', function (event) {
    if (event.key === 'Escape') {
      document.querySelectorAll('.metaui-filter-help[aria-expanded="true"]').forEach(closeHelp);
    }
  });
})(jQuery);

/* Study details from the authors' build-time study information, shown as a
   DataTables child row under the effect. The toggle is a native button; DT selects
   rows on mousedown, so that event is stopped (in the capture phase) for the toggle. */
(function ($) {
  'use strict';
  var activeButton = null, popover = null;
  function escHtml(s) {
    return String(s == null ? '' : s)
      .replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;')
      .replace(/"/g, '&quot;').replace(/'/g, '&#39;');
  }
  var quoteIcon = '<svg viewBox="0 0 16 16" fill="currentColor" aria-hidden="true" focusable="false"><path d="M1.6 9.6C1.6 6.3 3.2 4.2 6.2 3.4l.5 1.2C5.1 5.2 4.4 6.1 4.3 7a2.6 2.6 0 1 1-2.7 2.6z"/><path d="M8.6 9.6c0-3.3 1.6-5.4 4.6-6.2l.5 1.2c-1.6.6-2.3 1.5-2.4 2.4a2.6 2.6 0 1 1-2.7 2.6z"/></svg>';
  // Keep the last word (or a trailing "[source N]" suffix) with the trigger in one non-breaking
  // span so the icon never drops onto a line of its own, while letting long bracketed subtitles
  // or ultra-long tokens wrap normally on narrow viewports.
  function splitRefName(raw) {
    var clean = String(raw == null ? '' : raw).replace(/\s+$/, '');
    var m = clean.match(/[\s\u00a0](\[source\s+\d+\])$/i);
    if (m) {
      var prefix = clean.slice(0, m.index + 1);
      return [prefix, m[1], /\S{25,}/.test(prefix)];
    }
    var ws = clean.match(/[ \t\r\n]+(?=[^ \t\r\n]+$)/);
    var head = ws ? clean.slice(0, ws.index + ws[0].length) : '';
    var tail = ws ? clean.slice(ws.index + ws[0].length) : clean;
    if (tail.length > 24) {
      var nb = tail.lastIndexOf('\u00a0');
      if (nb >= 0) {
        head += tail.slice(0, nb) + ' ';
        tail = tail.slice(nb + 1);
      }
    }
    // Keep long unbroken tokens breakable in narrow tables while still anchoring the final
    // characters to the icon so the trigger never orphans onto a line of its own.
    if (tail.length > 24) {
      head += tail.slice(0, -8);
      return [head, tail.slice(-8), true];
    }
    return [head, tail, /\S{25,}/.test(head)];
  }
  window.metaUI_render_ref = function (data, type, row) {
    if (type !== 'display') return data;
    var raw = String(data == null ? '' : data);
    var details = row && row[row.length - 1];
    if (!details) return escHtml(raw);
    var parts = splitRefName(raw);
    var plainName = raw.replace(/\u00a0/g, ' ').trim();
    var title = escHtml(row[row.length - 2] || '');
    var aria = escHtml('Reference for ' + plainName);
    var btn = '<button type="button" class="metaui-ref-toggle" aria-haspopup="dialog" aria-expanded="false" aria-label="' +
      aria + '"' + (title ? ' title="' + title + '"' : '') + '>' + quoteIcon + '</button>';
    var headHtml = parts[2] ? '<span class="metaui-ref-break">' + escHtml(parts[0]) + '</span>' : escHtml(parts[0]);
    if (!parts[1]) return headHtml + btn;
    return headHtml + '<span class="metaui-ref-nw">' + escHtml(parts[1]) + btn + '</span>';
  };
  function ensurePopover() {
    if (popover && document.body.contains(popover)) return popover;
    popover = document.createElement('div');
    popover.id = 'metaui-ref-popover';
    popover.className = 'metaui-popover';
    popover.setAttribute('role', 'dialog');
    popover.setAttribute('aria-label', 'Reference details');
    popover.setAttribute('tabindex', '-1');
    popover.hidden = true;
    popover.innerHTML = '<div class="metaui-popover-header"><span class="metaui-popover-title">Reference</span>' +
      '<button type="button" class="metaui-popover-close" aria-label="Close reference">&times;</button></div>' +
      '<div class="metaui-popover-body"></div>';
    document.body.appendChild(popover);
    return popover;
  }
  function positionPopover(btn, el) {
    if (!btn || !el || el.hidden) return;
    var rect = btn.getBoundingClientRect();
    var vw = window.innerWidth, vh = window.innerHeight, margin = 12;
    el.style.maxWidth = Math.min(540, vw - margin * 2) + 'px';
    el.style.left = margin + 'px';
    el.style.top = '0px';
    var w = el.offsetWidth, h = el.offsetHeight;
    var left = Math.min(Math.max(margin, rect.left), Math.max(margin, vw - w - margin));
    var spaceBelow = vh - rect.bottom - margin;
    var spaceAbove = rect.top - margin;
    var top = (spaceBelow >= h || spaceBelow >= spaceAbove)
      ? Math.min(vh - h - margin, rect.bottom + 6)
      : Math.max(margin, rect.top - h - 6);
    top = Math.max(margin, Math.min(vh - h - margin, top));
    el.style.left = Math.round(left + window.scrollX) + 'px';
    el.style.top = Math.round(top + window.scrollY) + 'px';
  }
  function closePopover(restoreFocus) {
    if (!popover || popover.hidden) return;
    popover.hidden = true;
    var btn = activeButton;
    activeButton = null;
    if (btn) {
      btn.setAttribute('aria-expanded', 'false');
      btn.removeAttribute('aria-controls');
      if (restoreFocus && document.body.contains(btn)) btn.focus();
    }
  }
  // DataTables selects rows on mousedown; reference triggers must not.
  document.addEventListener('mousedown', function (event) {
    if (event.target.closest && event.target.closest('.metaui-ref-toggle')) event.stopPropagation();
  }, true);
  $(document).on('click', '.metaui-ref-toggle', function (event) {
    event.preventDefault();
    event.stopPropagation();
    var button = this;
    if (activeButton === button && popover && !popover.hidden) {
      closePopover(true);
      return;
    }
    var tr = $(button).closest('tr');
    var dt = tr.closest('table').DataTable();
    var data = dt.row(tr).data();
    if (!data || !data[data.length - 1]) return;
    closePopover(false);
    var el = ensurePopover();
    var titleEl = el.querySelector('.metaui-popover-title');
    var label = (button.getAttribute('aria-label') || '').replace(/^(?:Show )?[Rr]eference for /, '');
    titleEl.textContent = label || 'Reference';
    el.setAttribute('aria-label', button.getAttribute('aria-label') || 'Reference details');
    el.querySelector('.metaui-popover-body').innerHTML = data[data.length - 1];
    el.hidden = false;
    activeButton = button;
    button.setAttribute('aria-expanded', 'true');
    button.setAttribute('aria-controls', el.id);
    positionPopover(button, el);
    el.querySelector('.metaui-popover-close').focus();
  });
  $(document).on('click', '#metaui-ref-popover .metaui-popover-close', function () {
    closePopover(true);
  });
  document.addEventListener('click', function (event) {
    if (!popover || popover.hidden) return;
    if (popover.contains(event.target) || (activeButton && activeButton.contains(event.target))) return;
    closePopover(false);
  });
  document.addEventListener('keydown', function (event) {
    if (event.key === 'Escape' && popover && !popover.hidden) {
      event.preventDefault();
      closePopover(true);
    }
  });
  $(document).on('draw.dt', '#sample_table table', function () {
    if (activeButton && !document.body.contains(activeButton)) closePopover(false);
  });
  $(document).on('shiny:value', function (event) {
    if (event.name === 'sample_table') closePopover(false);
  });
  window.addEventListener('resize', function () {
    if (activeButton && popover && !popover.hidden) positionPopover(activeButton, popover);
  });

  // Copies the reference as rich text (italics, link) with a plain-text alternative. The copy
  // event works without a secure context, which the async clipboard API requires.
  function copyReference(html, text) {
    var copied = false;
    var listener = function (event) {
      event.clipboardData.setData('text/html', html);
      event.clipboardData.setData('text/plain', text);
      event.preventDefault();
      copied = true;
    };
    document.addEventListener('copy', listener);
    try { document.execCommand('copy'); } catch (error) {}
    document.removeEventListener('copy', listener);
    return copied;
  }
  $(document).on('click', '.metaui-copy-ref', function () {
    var button = this;
    var cite = $(button).closest('.metaui-study-ref').find('.metaui-study-cite')[0];
    var status = $(button).siblings('.metaui-copy-status')[0];
    var text = cite.textContent.replace(/\s+/g, ' ').trim();
    var report = function (ok) {
      status.textContent = ok ? 'Reference copied' : 'Could not copy; select the reference instead';
      clearTimeout(button.metauiCopyTimer);
      button.metauiCopyTimer = setTimeout(function () { status.textContent = ''; }, 3000);
    };
    if (copyReference(cite.innerHTML, text)) return report(true);
    if (navigator.clipboard && navigator.clipboard.writeText) {
      navigator.clipboard.writeText(text).then(function () { report(true); }, function () { report(false); });
    } else report(false);
  });
})(jQuery);

/* Phones: the filters collapse behind a toggle so that results follow closely, and
   updating the results collapses them again and moves to the results. metaui.css hides the
   toggle and keeps the filters open on wider screens. */
(function ($) {
  'use strict';
  var phone = window.matchMedia('(max-width: 767px)');
  function setOpen(open) {
    var toggle = document.querySelector('.metaui-filters-toggle');
    if (!toggle) return;
    toggle.setAttribute('aria-expanded', String(open));
    toggle.textContent = open ? 'Hide filters and downloads' : 'Filters and downloads';
    document.getElementById(toggle.getAttribute('aria-controls')).classList.toggle('metaui-open', open);
  }
  $(document).on('click', '.metaui-filters-toggle', function () {
    setOpen(this.getAttribute('aria-expanded') !== 'true');
  });
  $(document).on('click', '#go', function (event, detail) {
    if (!phone.matches || (detail && detail.auto)) return;
    setOpen(false);
    var results = document.getElementById('metaui_results');
    if (!results) return;
    // Re-rendering outputs briefly collapse the results, and the browser then resets the
    // scroll position. Hold their height and keep them in view until the analysis has
    // settled, unless the visitor moves first.
    results.style.minHeight = Math.max(results.offsetHeight, window.innerHeight) + 'px';
    var show = function () { results.scrollIntoView({ block: 'start' }); };
    var done = false;
    var watch = function () {
      if (!done && Math.abs(results.getBoundingClientRect().top) > 40) window.requestAnimationFrame(show);
    };
    var finish = function () {
      if (done) return;
      done = true;
      results.style.minHeight = '';
      $(window).off('scroll', watch).off('touchstart wheel keydown', finish);
    };
    $(window).on('scroll', watch).one('touchstart wheel keydown', finish);
    setTimeout(function () { if (!done) show(); }, 50);
    $(document).one('shiny:idle', function () {
      setTimeout(function () { if (!done) show(); setTimeout(finish, 300); }, 150);
    });
    setTimeout(finish, 20000);
  });
})(jQuery);

/* The empty state's reset link uses the panel's Reset button. */
(function ($) {
  'use strict';
  $(document).on('click', '.metaui-reset-link', function () { document.getElementById('resetFilters').click(); });
})(jQuery);

/* Forest plot: a study's combined row opens to show its effects. */
(function ($) {
  'use strict';
  function setStudy(row, open) {
    var button = row.querySelector('.metaui-forest-toggle');
    if (button) button.setAttribute('aria-expanded', String(open));
    for (var next = row.nextElementSibling; next && next.classList.contains('metaui-forest-effect'); next = next.nextElementSibling)
      next.classList.toggle('metaui-forest-closed', !open);
  }
  $(document).on('click', '.metaui-forest-toggle', function () {
    setStudy(this.closest('tr'), this.getAttribute('aria-expanded') !== 'true');
  });
  // Effects under each moderator level: no dot covers another, at whatever width the row has.
  var phone = window.matchMedia('(max-width: 767px)');
  function spreadDots(again) {
    var moved = false, anyBars = false, mostInBar = 0;
    document.querySelectorAll('.metaui-moderators').forEach(function (table) {
      var tracks = Array.prototype.slice.call(table.querySelectorAll('tbody .metaui-track'));
      var dotCount = function (track) { return track.querySelectorAll('.metaui-track-dot').length; };
      // A level with many effects would run very tall, so it becomes a histogram: sooner on phones.
      var crowded = function (track) { return dotCount(track) >= (phone.matches ? 25 : 100); };
      var binWidth = function (width) { return Math.max(4, width / 60); };
      var binsOf = function (track, width) {
        var bins = {};
        track.querySelectorAll('.metaui-track-dot').forEach(function (dot) {
          var bin = Math.floor(parseFloat(dot.style.left) / 100 * width / binWidth(width));
          bins[bin] = (bins[bin] || 0) + 1;
        });
        return bins;
      };
      // Bars share one scale, so that their heights compare across levels.
      var tallestBin = 1;
      tracks.filter(crowded).forEach(function (track) {
        var bins = binsOf(track, track.clientWidth);
        Object.keys(bins).forEach(function (bin) { tallestBin = Math.max(tallestBin, bins[bin]); });
      });
      if (tracks.some(crowded)) { anyBars = true; mostInBar = Math.max(mostInBar, tallestBin); }
      // One shrink per table, so a dot's size means the same in every row.
      var largest = Math.max.apply(null, tracks.filter(function (track) { return !crowded(track); }).map(dotCount).concat(1));
      var crowd = Math.max(.75, Math.min(1, Math.sqrt(60 / Math.max(largest, 1))));
      tracks.forEach(function (track) {
        var width = track.clientWidth;
        if (!width || track.dataset.spreadWidth === String(width)) return;
        track.dataset.spreadWidth = width;
        if (!dotCount(track)) return;
        var oldBars = track.querySelector('.metaui-track-hist');
        if (oldBars) oldBars.remove();
        var markY = parseFloat(getComputedStyle(track).getPropertyValue('--metaui-mark-y')) || 19;
        if (crowded(track)) {
          var bins = binsOf(track, width), hist = document.createElement('div');
          hist.className = 'metaui-track-hist';
          hist.style.top = (markY + 9) + 'px';
          Object.keys(bins).forEach(function (bin) {
            var bar = document.createElement('i');
            bar.className = 'metaui-track-bar';
            bar.dataset.count = bins[bin];
            bar.title = bins[bin] + (bins[bin] === 1 ? ' effect' : ' effects');
            bar.style.left = (bin * binWidth(width)) + 'px';
            bar.style.width = (binWidth(width) - .5) + 'px';
            bar.style.height = Math.max(2, bins[bin] / tallestBin * 30) + 'px';
            hist.appendChild(bar);
          });
          track.appendChild(hist);
          track.querySelectorAll('.metaui-track-dot').forEach(function (dot) { dot.style.display = 'none'; });
          track.style.minHeight = track.closest('tr').style.minHeight = (markY + 42) + 'px';
          if (track.clientWidth !== width) moved = true;
          return;
        }
        track.querySelectorAll('.metaui-track-dot').forEach(function (dot) { dot.style.display = ''; });
        var shrink = crowd * (width < 220 ? .75 : 1), placed = [], lowest = 0;
        var dots = Array.prototype.map.call(track.querySelectorAll('.metaui-track-dot'), function (dot) {
          if (!dot.dataset.size) dot.dataset.size = parseFloat(dot.style.width) || 6;
          return { el: dot, x: parseFloat(dot.style.left) / 100 * width, d: dot.dataset.size * shrink };
        }).sort(function (a, b) { return b.d - a.d || a.x - b.x; });
        dots.forEach(function (dot) {
          var y = 0;
          var clash = function (other) { return Math.hypot(other.x - dot.x, other.y - y) < (other.d + dot.d) / 2 + 1; };
          while (placed.some(clash)) y += .5;
          dot.y = y;
          placed.push(dot);
          lowest = Math.max(lowest, y + dot.d);
          dot.el.style.width = dot.el.style.height = dot.d + 'px';
          dot.el.style.margin = (-dot.d / 2) + 'px 0 0 ' + (-dot.d / 2) + 'px';
          dot.el.style.transform = 'translateY(' + (9 + dot.d / 2 + y) + 'px)';
        });
        var height = markY + 9 + lowest + 3;
        track.style.minHeight = height + 'px';
        track.closest('tr').style.minHeight = height + 'px';
        // Taller rows can bring in a scrollbar, which narrows the track.
        if (track.clientWidth !== width) moved = true;
      });
    });
    // The key names only what is drawn: dots, bars or both.
    document.querySelectorAll('.metaui-dots-note').forEach(function (note) {
      note.hidden = !Array.prototype.some.call(document.querySelectorAll('.metaui-moderators .metaui-track-dot'), function (dot) { return dot.style.display !== 'none'; });
    });
    document.querySelectorAll('.metaui-hist-note').forEach(function (note) {
      note.hidden = !anyBars;
      var most = note.querySelector('.metaui-hist-max');
      if (most) most.textContent = mostInBar;
    });
    if (moved && !again) spreadDots(true);
  }
  // These tables are restyled as blocks on phones, which would otherwise hide that they are tables.
  function markTables() {
    document.querySelectorAll('table.metaui-estimates:not([role])').forEach(function (table) {
      table.setAttribute('role', 'table');
      table.querySelectorAll('thead, tbody, tfoot').forEach(function (part) { part.setAttribute('role', 'rowgroup'); });
      table.querySelectorAll('tr').forEach(function (row) { row.setAttribute('role', 'row'); });
      table.querySelectorAll('th').forEach(function (cell) { cell.setAttribute('role', 'columnheader'); });
      table.querySelectorAll('td').forEach(function (cell) { cell.setAttribute('role', 'cell'); });
    });
  }
  $(markTables);
  // Where tick labels would touch, only every second (or third) is shown, always keeping zero.
  function thinAxes() {
    document.querySelectorAll('.metaui-axis').forEach(function (axis) {
      var ticks = Array.prototype.slice.call(axis.querySelectorAll('.metaui-axis-tick'));
      ticks.forEach(function (tick) { tick.style.visibility = ''; });
      if (!axis.clientWidth) return;
      var zero = Math.max(0, ticks.findIndex(function (tick) { return parseFloat(tick.textContent.replace('\u2212', '-')) === 0; }));
      var clash = function (shown) {
        return shown.some(function (tick, i) { return i > 0 && tick.getBoundingClientRect().left < shown[i - 1].getBoundingClientRect().right + 3; });
      };
      for (var step = 1; step <= 4; step++) {
        var shown = ticks.filter(function (tick, i) { return (i - zero) % step === 0; });
        if (!clash(shown)) break;
      }
      ticks.forEach(function (tick) { if (shown.indexOf(tick) < 0) tick.style.visibility = 'hidden'; });
    });
  }
  $(thinAxes);
  var spreadTimer;
  // A plot drawn in a hidden tab has no width to go by, and would overflow a phone.
  function fitPlots() {
    if (!window.Plotly) return;
    document.querySelectorAll('.tab-pane.active .js-plotly-plot').forEach(function (plot) {
      var target = plot.parentElement ? plot.parentElement.clientWidth : plot.clientWidth;
      var svg = plot.querySelector('.main-svg');
      var cur = (plot._fullLayout && plot._fullLayout.width) || (svg ? Math.round(svg.getBoundingClientRect().width) : 0);
      if (target && Math.abs(target - cur) > 2) window.Plotly.relayout(plot, { width: target });
    });
  }
  $(document).on('shiny:value shown.bs.tab', function () { setTimeout(function () { markTables(); spreadDots(); fitPlots(); restoreForest(); restoreModerators(); thinAxes(); }, 0); });
  $(document).on('plotly_afterplot shiny:visualchange', function () { setTimeout(fitPlots, 0); });
  // Covers window resizes and a scrollbar arriving as later outputs render.
  new ResizeObserver(function () { clearTimeout(spreadTimer); spreadTimer = setTimeout(function () { spreadDots(); fitPlots(); thinAxes(); }, 120); }).observe(document.documentElement);
  // Two-way view switches (metaUI_switch in helpers.R): pressing the other option changes the view.
  function press(group, value) {
    group.querySelectorAll('button').forEach(function (button) { button.setAttribute('aria-pressed', String(button.dataset.value === value)); });
  }
  var forestAll = false;
  $(document).on('click', '.metaui-switch button', function () {
    if (this.getAttribute('aria-pressed') === 'true') return;
    var value = this.dataset.value;
    press(this.closest('.metaui-switch'), value);
    if (this.classList.contains('metaui-forest-all')) {
      forestAll = value === 'effects';
      this.closest('.shiny-html-output').querySelectorAll('.metaui-forest-study').forEach(function (row) { setStudy(row, forestAll); });
    } else if (this.classList.contains('metaui-forest-sort')) {
      forestFocus = { selector: '.metaui-forest-sort[data-value="' + value + '"]', index: 0 };
      Shiny.setInputValue('forest_sort', value, { priority: 'event' });
    } else if (this.classList.contains('metaui-moderator-effects')) {
      moderatorFocus = true;
      Shiny.setInputValue('moderator_effects', value === 'show', { priority: 'event' });
    } else if (this.classList.contains('metaui-sample-view')) {
      Shiny.setInputValue('sample_view', value, { priority: 'event' });
    } else if (this.classList.contains('metaui-loo-unit')) {
      Shiny.setInputValue('loo_unit', value, { priority: 'event' });
    } else if (this.classList.contains('metaui-bias-effect')) {
      Shiny.setInputValue('bias_effect_selection', value, { priority: 'event' });
    }
  });
  // The server sends one page at a time, so a new page takes on the visitor's current view.
  var forestFocus = null;
  function restoreForest() {
    var table = document.querySelector('.metaui-forest:not([data-restored])');
    if (!table) return;
    table.dataset.restored = 'true';
    var box = table.closest('.shiny-html-output'), all = box.querySelector('.metaui-forest-all');
    if (forestAll && all) {
      press(all.closest('.metaui-switch'), 'effects');
      box.querySelectorAll('.metaui-forest-study').forEach(function (row) { setStudy(row, true); });
    }
    if (!forestFocus) return;
    var button = box.querySelectorAll(forestFocus.selector)[forestFocus.index];
    if (button && button.disabled) button = button.closest('p').querySelector('button:not([disabled])');
    // From the pager under the table, the new page starts back at the top, and focus goes there too.
    var fromBottom = forestFocus.index === 1;
    if (fromBottom) { button = box.querySelectorAll(forestFocus.selector)[0]; if (button && button.disabled) button = button.closest('p').querySelector('button:not([disabled])'); }
    if (button) button.focus({ preventScroll: true });
    if (fromBottom && button) button.closest('p').scrollIntoView();
    forestFocus = null;
  }
  $(document).on('click', '.metaui-forest-prev, .metaui-forest-next', function () {
    var selector = this.classList.contains('metaui-forest-next') ? '.metaui-forest-next' : '.metaui-forest-prev';
    forestFocus = { selector: selector, index: Array.prototype.indexOf.call(this.closest('.shiny-html-output').querySelectorAll(selector), this) };
    Shiny.setInputValue('forest_page', Number(this.dataset.page), { priority: 'event' });
  });
  $(document).on('change', '.metaui-forest-page', function () {
    forestFocus = { selector: '.metaui-forest-page', index: Array.prototype.indexOf.call(this.closest('.shiny-html-output').querySelectorAll('.metaui-forest-page'), this) };
    Shiny.setInputValue('forest_page', Number(this.value), { priority: 'event' });
  });
  var moderatorFocus = false;
  function restoreModerators() {
    if (!moderatorFocus) return;
    var button = document.querySelector('.metaui-moderator-effects[aria-pressed="true"]');
    if (button) button.focus({ preventScroll: true });
    moderatorFocus = false;
  }
})(jQuery);

/* Phones: tables with four or more columns reflow into one card per row (metaui.css).
   Each cell is labelled with its column heading. Tables whose first column names the
   row (models, studies) use it as the card title. static_stack_table() in the package
   applies the same labels to the script-free static preview. */
(function ($) {
  'use strict';
  var numeric = /^[\s\d.,%<>=+\-−[\]()]*$|^NA$/;
  function stack(table) {
    var head = table.tHead;
    if (!head || !head.rows.length || !table.tBodies.length) return;
    var names = Array.prototype.map.call(head.rows[head.rows.length - 1].cells,
      function (cell) { return cell.textContent.replace(/\s+/g, ' ').trim(); });
    if (names.length < 4) return;
    var rows = [];
    Array.prototype.forEach.call(table.tBodies, function (body) {
      Array.prototype.forEach.call(body.rows, function (row) {
        if (row.cells.length === names.length) rows.push(row); // not child or "no data" rows
      });
    });
    rows.forEach(function (row) {
      Array.prototype.forEach.call(row.cells, function (cell, i) {
        cell.setAttribute('data-label', names[i]);
        cell.toggleAttribute('data-empty', !cell.textContent.trim() && !cell.querySelector('img, svg, button, input'));
      });
    });
    // Columns empty in every row are hidden on cards, so their sort buttons go too.
    Array.prototype.forEach.call(head.rows[head.rows.length - 1].cells, function (th, i) {
      th.toggleAttribute('data-empty', rows.length > 0 && rows.every(function (row) { return row.cells[i].hasAttribute('data-empty'); }));
    });
    var named = rows.length && rows.every(function (row) { return !numeric.test(row.cells[0].textContent.trim()); });
    table.classList.add('metaui-stack');
    table.classList.toggle('metaui-stack-named', named);
    // DataTables headers stay visible on phones as sort buttons when sorting is useful.
    table.classList.toggle('metaui-stack-sortable', rows.length > 1 && !!head.querySelector('.sorting, .sorting_asc, .sorting_desc, .dt-orderable-asc, .dt-orderable-desc'));
  }
  function stackAll() { document.querySelectorAll('.tab-content table:not(.metaui-custom)').forEach(stack); }
  var timer;
  function schedule() { clearTimeout(timer); timer = setTimeout(stackAll, 30); }
  $(document).on('draw.dt', function (event, settings) { if (settings && settings.nTable) stack(settings.nTable); });
  document.addEventListener('DOMContentLoaded', function () {
    var results = document.querySelector('.tab-content') || document.body;
    new MutationObserver(schedule).observe(results, { childList: true, subtree: true });
    schedule();
  });
})(jQuery);

/* Filters the visitor has narrowed stand out from the untouched ones. */
(function ($) {
  var timer;
  function unchecked(box) {
    var check = box && box.querySelector('input[type=checkbox]');
    return !!check && !check.checked;
  }
  function mark() {
    document.querySelectorAll('form.well .shiny-input-container').forEach(function (box) {
      var select = box.querySelector('select[multiple]');
      var slider = box.querySelector('.js-range-slider');
      var narrowed = false;
      if (select) narrowed = select.selectedOptions.length < select.options.length;
      else if (slider) {
        var range = $(slider).data('ionRangeSlider');
        var missing = slider.id && document.getElementById(slider.id + '_include_NA');
        narrowed = (!!range && (range.result.from !== range.result.min || range.result.to !== range.result.max)) ||
          (!!missing && !missing.checked && !missing.closest('.metaui-no-missing'));
      } else if (box.classList.contains('shiny-input-checkboxgroup')) {
        narrowed = Array.prototype.some.call(box.querySelectorAll('input[type=checkbox]'), function (check) { return !check.checked; });
      } else if (/_include_NA$/.test((box.querySelector('input[type=checkbox]') || {}).id || '')) {
        narrowed = unchecked(box) && !box.classList.contains('metaui-no-missing');
      }
      box.classList.toggle('metaui-narrowed', narrowed);
    });
  }
  $(document).on('shiny:inputchanged', function () { clearTimeout(timer); timer = setTimeout(mark, 60); });
})(jQuery);

/* Shiny draws a tab only when the visitor opens it. A tab opened before it is ready for the
   current analysis shows one message, never empty headings or the previous selection's results. */
(function ($) {
  var ready = new WeakSet();
  var analysis = 0;
  var GIVE_UP = 60000;    // An opened tab shows what it has after this long, without being counted as ready.
  var asked = 0, answers = {};
  // Outputs that have had a value or an error. One drawn inside another (a table inside a
  // panel) is bound only when its parent arrives, and asks for its own value after that.
  var received = new WeakSet();
  $(document).on('shiny:value shiny:error', function (event) { received.add(event.target); });
  // An output drawn again inside a redrawn panel takes the value Shiny already holds, without a
  // shiny:value event; without this, its tab would wait until GIVE_UP. Values still to come
  // arrive while Shiny is busy, which whenSettled() waits out.
  $(document).on('shiny:bound', function (event) {
    var app = window.Shiny && Shiny.shinyapp, id = event.target.id;
    if (event.bindingType === 'output' && app && id && ((app.$values && app.$values[id] !== undefined) || (app.$errors && app.$errors[id] !== undefined)))
      received.add(event.target);
  });
  function waiting(pane) {
    return !!pane && Array.prototype.some.call(pane.querySelectorAll('.shiny-bound-output'), function (output) {
      return output.offsetParent !== null && !received.has(output);
    });
  }

  function panes() {
    return Array.prototype.map.call(document.querySelectorAll('#metaui_results .nav-tabs > li > a'), function (link) {
      var pane = document.querySelector(link.getAttribute('href'));
      if (pane) {
        pane.setAttribute('data-metaui-title', link.textContent.trim());
        if (!pane.querySelector(':scope > .metaui-pane-status')) {
          var status = document.createElement('div');
          status.className = 'metaui-pane-status';
          status.setAttribute('role', 'status');
          pane.insertBefore(status, pane.firstChild);
        }
      }
      return pane;
    }).filter(Boolean);
  }
  var listening = false;
  function listen() {
    if (listening || !window.Shiny || !Shiny.addCustomMessageHandler) return;
    listening = true;
    Shiny.addCustomMessageHandler('metaui_drawn', function (id) { if (answers[id]) answers[id](); });
  }
  listen();
  $(document).on('shiny:connected', listen);
  // Calls done once the server has answered for the outputs just shown and fallen quiet. The
  // server answers after it has started on them, so the wait never ends on elapsed time alone.
  // Returns a function that cancels the wait.
  function whenSettled(done, pane) {
    var id = ++asked, sent = Date.now(), quietFor = 0, quiet, cancelled = false;
    var check = function () {
      clearTimeout(quiet);
      if (quietFor && !document.documentElement.classList.contains('shiny-busy')) quiet = setTimeout(function () { if (!waiting(pane)) finish(); }, quietFor);
    };
    var stop = function () {
      cancelled = true;
      clearTimeout(quiet);
      delete answers[id];
      $(document).off('shiny:busy shiny:idle shiny:value shiny:error', check);
    };
    var finish = function () { stop(); done(); };
    // Outputs drawn from a new value can ask for more, one round trip later.
    // The answer comes after the server's work, so its delay overstates the network's; outputs
    // still to be bound are caught by waiting(), so a short quiet spell is enough.
    answers[id] = function () { delete answers[id]; quietFor = Math.max(150, Math.min(400, Date.now() - sent)); check(); };
    $(document).on('shiny:busy shiny:idle shiny:value shiny:error', check);
    // After Shiny has reported which outputs are now visible.
    setTimeout(function () { if (!cancelled) Shiny.setInputValue('metaui_drawn', id, { priority: 'event' }); }, 10);
    return stop;
  }
  var filtersDirty = false;
  $(document).on('input change changed.bs.select', '#filters, #z_score_filter, #computation', function () {
    filtersDirty = true;
  });
  function newAnalysis() {
    analysis += 1;
    filtersDirty = false;
    ready = new WeakSet();
  }
  // Clicking Update with changed filters puts every tab out of date at once; a no-op click
  // when filters have not changed must not discard already-drawn tabs (since Shiny skips
  // re-sending an unchanged selection_overview value).
  $(document).on('click', '#go', function () {
    var banner = document.getElementById('metaui_stale_banner');
    var overview = document.getElementById('selection_overview');
    var hasOverview = !!(overview && overview.textContent.trim());
    var hasChange = filtersDirty || this.classList.contains('metaui-needs-run') ||
      !!(banner && banner.classList.contains('metaui-visible'));
    if (!hasOverview || hasChange) newAnalysis();
  });
  // Saved opening results stay until the server has real values: before the first analysis
  // starts, each output reports a silent error that would blank the page for a moment.
  $(document).on('shiny:error', function (event) {
    if (event.target.hasAttribute && event.target.hasAttribute('data-metaui-opening') && event.error.type && event.error.type.indexOf('shiny.silent.error') >= 0) event.preventDefault();
  });
  $(document).on('shiny:value', function (event) {
    if (event.target.removeAttribute) event.target.removeAttribute('data-metaui-opening');
    if (event.name !== 'selection_overview') return;
    newAnalysis();
    var active = document.querySelector('#metaui_results .tab-pane.active');
    if (active) ready.add(active);
  });
  // The message goes up before the tab appears, and the wait starts once Shiny has seen it shown.
  $(document).on('hide.bs.tab', '#metaui_results .nav-tabs a', function () {
    var pane = document.querySelector(this.getAttribute('href'));
    if (pane && pane.metauiCancelWait) pane.metauiCancelWait();
  });
  $(document).on('show.bs.tab', '#metaui_results .nav-tabs a', function () {
    var pane = document.querySelector(this.getAttribute('href'));
    if (!pane || ready.has(pane) || !pane.querySelector('.shiny-bound-output') || pane.classList.contains('metaui-pane-loading')) return;
    var status = pane.querySelector(':scope > .metaui-pane-status');
    pane.classList.add('metaui-pane-loading');
    if (status) status.textContent = 'Preparing ' + pane.getAttribute('data-metaui-title') + '\u2026';
  });
  $(document).on('shown.bs.tab', '#metaui_results .nav-tabs a', function () {
    var pane = document.querySelector(this.getAttribute('href'));
    if (!pane || !pane.classList.contains('metaui-pane-loading') || pane.metauiWaiting) return;
    var forAnalysis = analysis, status = pane.querySelector(':scope > .metaui-pane-status'), giveUp, cancel;
    var end = function (completed) {
      clearTimeout(giveUp);
      if (cancel) cancel();
      pane.metauiWaiting = false;
      pane.metauiCancelWait = null;
      pane.classList.remove('metaui-pane-loading');
      if (status) status.textContent = '';
      if (completed && forAnalysis === analysis && pane.classList.contains('active')) ready.add(pane);
    };
    pane.metauiWaiting = true;
    pane.metauiCancelWait = function () { end(false); };
    cancel = whenSettled(function () { end(true); }, pane);
    giveUp = setTimeout(function () { end(false); }, GIVE_UP);
  });
  document.addEventListener('DOMContentLoaded', panes);
})(jQuery);


/* Copy link: the address that reopens this selection goes to the clipboard. Plain http pages
   cannot use the clipboard API, so the copy event and a hidden text field try synchronously
   there; failing both, the link is shown selected in a text box for the visitor to copy. */
(function ($) {
  var checkIcon = '<svg viewBox="0 0 16 16" width="14" height="14" aria-hidden="true" focusable="false" class="metaui-check-icon"><path d="M3 8.5L6.5 12L13 4.5" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  function copyViaEvent(url) {
    var wrote = false, ok = false;
    var listener = function (event) {
      if (!event.clipboardData) return;
      event.clipboardData.setData('text/plain', url);
      event.preventDefault();
      wrote = true;
    };
    document.addEventListener('copy', listener);
    try { ok = document.execCommand('copy'); } catch (e) { ok = false; }
    document.removeEventListener('copy', listener);
    return !!(ok && wrote);
  }
  function copyViaTextarea(url, returnFocus) {
    var field = document.createElement('textarea');
    field.value = url;
    field.setAttribute('readonly', '');
    field.style.cssText = 'position:fixed;top:0;left:0;width:1px;height:1px;padding:0;border:0;opacity:0;';
    document.body.appendChild(field);
    try { field.focus({ preventScroll: true }); } catch (e) { field.focus(); }
    field.select();
    try { field.setSelectionRange(0, url.length); } catch (e) {}
    var ok = false;
    try { ok = document.execCommand('copy'); } catch (e) { ok = false; }
    document.body.removeChild(field);
    if (returnFocus && typeof returnFocus.focus === 'function') {
      try { returnFocus.focus({ preventScroll: true }); } catch (e) {}
    }
    return !!ok;
  }
  function fallback(url, button) {
    return copyViaEvent(url) || copyViaTextarea(url, button);
  }
  // A static export runs the app in a frame; the link must open the page around it.
  function staticPage() {
    if (window.parent === window || !/\/app_[^/]+\/$/.test(location.pathname)) return null;
    try { return window.parent.location.href; } catch (e) { return null; }
  }
  $(document).on('click', '.metaui-copy-link', function () {
    var button = this;
    var seq = (button.metauiCopySeq = (button.metauiCopySeq || 0) + 1);
    var page = staticPage();
    var url = new URL(button.getAttribute('data-href'), page || window.location.href).href;
    var status = button.parentNode.querySelector('.metaui-copy-status');
    clearTimeout(button.metauiTimer);
    if (status) clearTimeout(status.metauiTimer);
    // Filters changed but not applied are not in the link, which holds the results shown.
    var pending = document.querySelector('#metaui_stale_banner.metaui-visible');
    var copied = pending ? 'Copied. This link reflects the current results, not your unapplied filter changes.' : 'Copied.';
    if (button.metauiOrigHtml === undefined) button.metauiOrigHtml = button.innerHTML;
    var resetButton = function () {
      clearTimeout(button.metauiTimer);
      button.classList.remove('metaui-copied');
      if (button.metauiOrigHtml !== undefined) button.innerHTML = button.metauiOrigHtml;
    };
    var show = function (ok) {
      if (seq !== button.metauiCopySeq) return;
      if (status) clearTimeout(status.metauiTimer);
      clearTimeout(button.metauiTimer);
      if (ok) {
        button.classList.add('metaui-copied');
        button.innerHTML = checkIcon + ' Copied';
        button.metauiTimer = setTimeout(function () {
          if (seq !== button.metauiCopySeq) return;
          resetButton();
        }, 3000);
        if (!status) return;
        status.classList.remove('metaui-copy-fallback');
        status.classList.toggle('sr-only', !pending);
        status.textContent = copied;
        status.metauiTimer = setTimeout(function () {
          if (seq !== button.metauiCopySeq) return;
          status.textContent = '';
          status.classList.remove('sr-only');
        }, pending ? 8000 : 3000);
        return;
      }
      resetButton();
      if (!status) return;
      status.classList.remove('sr-only');
      status.classList.add('metaui-copy-fallback');
      status.textContent = '';
      var prompt = document.createElement('span');
      prompt.className = 'metaui-copy-fallback-label';
      prompt.textContent = 'Copy this link:';
      var box = document.createElement('input');
      box.type = 'text';
      box.readOnly = true;
      box.className = 'form-control input-sm';
      box.value = url;
      box.setAttribute('aria-label', 'Link to this selection');
      box.addEventListener('click', function () { this.select(); });
      status.appendChild(prompt);
      status.appendChild(box);
      box.focus();
      box.select();
    };
    if (navigator.clipboard && typeof navigator.clipboard.writeText === 'function' && window.isSecureContext) {
      navigator.clipboard.writeText(url).then(function () { show(true); }, function () {
        if (seq !== button.metauiCopySeq) return;
        show(fallback(url, button));
      });
    } else {
      show(fallback(url, button));
    }
  });
})(jQuery);

/* Update results: a new fit can take several seconds, so the button, the sidebar status line
   and the banner above the results say that an update is running until the server signals
   metaui_fit_done for that run's go counter. Server-side shiny::Progress details are mirrored
   into the banner near the headline, including for uncached opening fits. */
(function ($) {
  'use strict';
  var run = 0, label = null, showTimer = null, dirty = false, observer = null, currentDone = null, lastDetail = '', active = false, expectedGo = 0, activeGo = 0, disabledByUs = false;
  function parts() {
    var go = document.getElementById('go');
    return {
      go: go,
      text: go && (go.querySelector('.action-label') || go),
      box: document.getElementById('apply_state_box'),
      banner: document.getElementById('metaui_stale_banner')
    };
  }
  function setDetail(detail) {
    if (detail === lastDetail) return;
    lastDetail = detail;
    var msg = detail ? ('Updating results: ' + detail + '…') : 'Updating results…';
    var p = parts();
    var bText = p.banner && p.banner.querySelector('.metaui-updating-text');
    if (bText && bText.textContent !== msg) bText.textContent = msg;
    var sNote = p.box && p.box.querySelector('.metaui-updating-note');
    if (sNote && sNote.textContent !== msg) sNote.textContent = msg;
  }
  function findFitNotification() {
    var notes = document.querySelectorAll('#shiny-notification-panel .shiny-progress-notification');
    for (var i = notes.length - 1; i >= 0; i--) {
      if (notes[i].metauiFitDone) continue;
      var msgEl = notes[i].querySelector('.progress-message');
      if (msgEl && msgEl.textContent.trim() === 'Updating results') return notes[i];
    }
    return null;
  }
  function markCurrentNotificationsDone() {
    var notes = document.querySelectorAll('#shiny-notification-panel .shiny-progress-notification');
    for (var i = 0; i < notes.length; i++) notes[i].metauiFitDone = true;
  }
  function show(detail) {
    active = true;
    var p = parts();
    if (p.go) {
      if (label === null) label = p.text.textContent;
      p.text.textContent = 'Updating…';
      p.go.classList.add('metaui-updating');
      p.go.setAttribute('aria-busy', 'true');
      if (!disabledByUs && !p.go.disabled) {
        p.go.disabled = true;
        disabledByUs = true;
      }
    }
    document.documentElement.classList.add('metaui-fitting');
    if (p.box) {
      var note = p.box.querySelector('.metaui-updating-note');
      if (!note) { note = document.createElement('span'); note.className = 'metaui-updating-note'; p.box.appendChild(note); }
      note.textContent = detail ? ('Updating results: ' + detail + '…') : 'Updating results…';
      p.box.classList.add('metaui-updating');
    }
    if (p.banner) {
      var bar = p.banner.querySelector('.metaui-updating-banner');
      if (!bar) {
        bar = document.createElement('span');
        bar.className = 'metaui-updating-banner';
        bar.innerHTML = '<span class="metaui-spinner" aria-hidden="true"></span><span class="metaui-updating-text">Updating results…</span>';
        p.banner.appendChild(bar);
      }
      p.banner.classList.add('metaui-updating');
    }
    if (detail) setDetail(detail);
  }
  function restore() {
    clearTimeout(showTimer);
    markCurrentNotificationsDone();
    active = false;
    lastDetail = '';
    document.documentElement.classList.remove('metaui-fitting');
    var p = parts();
    if (p.go && label !== null) p.text.textContent = label;
    label = null;
    if (p.go) {
      p.go.classList.remove('metaui-updating');
      p.go.removeAttribute('aria-busy');
      if (disabledByUs) {
        p.go.disabled = false;
        disabledByUs = false;
      }
    }
    if (p.box) {
      p.box.classList.remove('metaui-updating');
      var note = p.box.querySelector('.metaui-updating-note');
      if (note) note.remove();
    }
    if (p.banner) {
      p.banner.classList.remove('metaui-updating');
      var bar = p.banner.querySelector('.metaui-updating-banner');
      if (bar) bar.remove();
    }
    dirty = false;
  }
  function syncProgress() {
    var note = findFitNotification();
    if (!note) {
      if (active && !currentDone && !document.documentElement.classList.contains('shiny-busy')) restore();
      return;
    }
    var detailEl = note.querySelector('.progress-detail');
    var txt = detailEl ? detailEl.textContent.trim() : '';
    // Uncached opening fits (such as opening_results = FALSE or static exports) emit a server
    // progress notification without a user click; show the inline banner near the headline there too.
    if (!active) show(txt);
    else if (txt) setDetail(txt);
  }
  function startObserver() {
    if (observer || !document.body) return;
    observer = new MutationObserver(function (mutations) {
      for (var i = 0; i < mutations.length; i++) {
        var t = mutations[i].target;
        if (t && t.closest && t.closest('#shiny-notification-panel')) { syncProgress(); return; }
        var added = mutations[i].addedNodes;
        for (var j = 0; j < added.length; j++) {
          if (added[j].nodeType === 1 && (added[j].id === 'shiny-notification-panel' || added[j].querySelector && added[j].querySelector('.shiny-progress-notification'))) {
            syncProgress(); return;
          }
        }
      }
    });
    observer.observe(document.body, { childList: true, subtree: true, characterData: true });
  }
  $(document).on('input change changed.bs.select', '#filters, #z_score_filter', function () {
    dirty = true;
  });
  $(document).on('shiny:idle', function () {
    if (active && !currentDone && !findFitNotification()) { restore(); return; }
    if (active || !dirty) return;
    var p = parts();
    var needsRun = !!(p.go && p.go.classList.contains('metaui-needs-run'));
    var hasStale = !!(p.banner && p.banner.classList.contains('metaui-visible'));
    if (!needsRun && !hasStale) dirty = false;
  });
  var bindHandler = function () {
    startObserver();
    if (!window.Shiny || !window.Shiny.addCustomMessageHandler) return;
    window.Shiny.addCustomMessageHandler('metaui_fit_done', function (msg) {
      var doneGo = msg && msg.go !== undefined ? Number(msg.go) : 0;
      if (doneGo > activeGo) activeGo = doneGo;
      if (currentDone) {
        currentDone(doneGo);
      } else if (active && doneGo >= expectedGo) {
        // Completes an uncached opening fit that had no user click handler waiting on it.
        var clearOpening = function () {
          $(document).off('shiny:idle', clearOpening);
          if (!currentDone && active) restore();
        };
        if (!document.documentElement.classList.contains('shiny-busy')) restore();
        else $(document).on('shiny:idle', clearOpening);
      }
    });
  };
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', bindHandler);
  else bindHandler();

  $(document).on('click', '#go', function () {
    var banner = document.getElementById('metaui_stale_banner');
    var hasStale = !!(banner && banner.classList.contains('metaui-visible'));
    if (this.disabled || this.classList.contains('metaui-updating')) return;
    if (!this.classList.contains('metaui-needs-run') && !dirty && !hasStale) return;
    // Shiny's action-button handler binds before metaui.js and increments $(this).data('val')
    // (and sends it under 'go:shiny.action'), so read that exact counter for this click.
    var btnVal = Number($(this).data('val')) || 0;
    var inputVals = window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.$inputValues;
    var inputGo = Number(inputVals && (inputVals['go:shiny.action'] !== undefined ? inputVals['go:shiny.action'] : inputVals.go)) || 0;
    expectedGo = Math.max(btnVal, inputGo, expectedGo + 1, activeGo + 1);
    var targetGo = expectedGo;
    var mine = ++run, answered = false;
    clearTimeout(showTimer);
    if (hasStale) show();
    else showTimer = setTimeout(function () { if (mine === run && !answered) show(); }, 150);
    var finish = function () {
      clearTimeout(giveUp);
      if (currentDone === onDone) currentDone = null;
      $(document).off('shiny:idle', idle).off('shiny:disconnected', abort);
      if (mine === run) restore();
    };
    var onDone = function (doneGo) {
      if (mine !== run || (doneGo && doneGo < targetGo)) return;
      answered = true;
      clearTimeout(showTimer);
      if (!document.documentElement.classList.contains('shiny-busy')) finish();
    };
    var idle = function () { if (answered) finish(); };
    var abort = function () { finish(); };
    currentDone = onDone;
    var giveUp = setTimeout(finish, 300000);
    $(document).on('shiny:idle', idle).on('shiny:disconnected', abort);
  });
})(jQuery);

/* A disclosure opened near the foot of the filters scrolls into view above the sticky update bar. */
document.addEventListener('toggle', function (event) {
  var details = event.target;
  if (!details.open || !details.matches || !details.matches('form.well details')) return;
  var bar = document.querySelector('form.well .metaui-actions');
  if (!bar || getComputedStyle(bar).position !== 'sticky') return;
  details.style.scrollMarginBottom = (bar.offsetHeight + 12) + 'px';
  details.scrollIntoView({ block: 'nearest' });
}, true); // toggle does not bubble

/* Wide DataTables scroll sideways. While columns are out of view, a shade at the right edge
   (metaui.css) and a short note above the table say so. */
(function ($) {
  'use strict';
  function mark(scroller) {
    var table = scroller.querySelector(':scope > table.dataTable');
    if (!table) return;
    // Tables stacked into cards on phones have no columns to scroll to.
    var over = getComputedStyle(table).display !== 'block' && scroller.scrollWidth > scroller.clientWidth + 2;
    scroller.classList.toggle('metaui-overflow', over);
    var note = scroller.previousElementSibling && scroller.previousElementSibling.classList.contains('metaui-scroll-note') ? scroller.previousElementSibling : null;
    if (over && !note) {
      note = document.createElement('p');
      note.className = 'metaui-scroll-note';
      note.textContent = 'Scroll sideways for more columns →';
      scroller.parentNode.insertBefore(note, scroller);
    }
    if (note) note.hidden = !over;
  }
  var timer;
  function markAll() {
    clearTimeout(timer);
    timer = setTimeout(function () { document.querySelectorAll('.tab-content .metaui-dt-scroll').forEach(mark); }, 50);
  }
  $(document).on('draw.dt shown.bs.tab', markAll);
  window.addEventListener('resize', markAll);
})(jQuery);

/* The out-of-date banner above the results updates them, as the panel's button does. */
(function ($) {
  'use strict';
  $(document).on('click', '.metaui-banner-go', function () {
    var go = document.getElementById('go');
    if (go && !go.disabled) go.click();
  });
})(jQuery);

/* Range sliders for keyboard and screen readers. ion.rangeSlider gives its two handles one
   keyboard stop (the track) and no names, so each handle becomes its own named slider. The arrow
   keys, Page Up/Down, Home and End move it through the slider's own API, which fires the change
   that Shiny listens to. An update redraws the whole slider, so the roles are reapplied after
   every redraw. */
(function ($) {
  'use strict';
  function instance(input) { return input && $(input).data('ionRangeSlider'); }
  // The filter's name, without the chosen range and help mark that metaui adds to its label.
  function filterName(input) {
    var box = input.closest('.shiny-input-container');
    var label = document.getElementById(input.id + '-label') || (box && box.querySelector('.control-label'));
    if (!label) return input.id;
    var copy = label.cloneNode(true);
    copy.querySelectorAll('.metaui-range, .metaui-filter-help').forEach(function (el) { el.remove(); });
    return copy.textContent.replace(/\s+/g, ' ').trim();
  }
  function shown(slider, value) {
    try { return String(slider.decorate(slider._prettify(value), value)); } catch (e) { return String(value); }
  }
  function enhance(input) {
    var slider = instance(input), box = input.previousElementSibling;
    if (!slider || !box || !box.classList.contains('irs')) return;
    var r = slider.result, double = slider.options.type === 'double', name = filterName(input);
    // The readonly field repeats the handles' values, and the track and scale only draw them.
    input.setAttribute('aria-hidden', 'true');
    box.querySelectorAll('.irs-line, .irs-grid').forEach(function (el) { el.setAttribute('aria-hidden', 'true'); el.setAttribute('tabindex', '-1'); });
    [['from', '.irs-handle.from'], ['to', '.irs-handle.to'], ['from', '.irs-handle.single']].forEach(function (pair) {
      var handle = box.querySelector(pair[1]), end = pair[0];
      if (!handle) return;
      handle.dataset.metauiEnd = end;
      handle.setAttribute('role', 'slider');
      handle.setAttribute('tabindex', slider.options.disable ? '-1' : '0');
      handle.setAttribute('aria-label', double ? name + (end === 'from' ? ', lower end' : ', upper end') : name);
      handle.setAttribute('aria-orientation', 'horizontal');
      // Each end can move only up to the other.
      handle.setAttribute('aria-valuemin', end === 'to' ? r.from : r.min);
      handle.setAttribute('aria-valuemax', end === 'from' && double ? r.to : r.max);
      handle.setAttribute('aria-valuenow', r[end]);
      handle.setAttribute('aria-valuetext', shown(slider, r[end]));
      handle.toggleAttribute('aria-disabled', !!slider.options.disable);
    });
  }
  function enhanceAll() { document.querySelectorAll('input.js-range-slider').forEach(enhance); }
  $(document).on('keydown', '.irs-handle[role="slider"]', function (event) {
    var box = this.closest('[class*="js-irs-"]'), input = box && box.nextElementSibling, slider = instance(input);
    if (!slider || slider.options.disable) return;
    var r = slider.result, end = this.dataset.metauiEnd, step = slider.options.step || 1;
    var page = Math.max(step, Math.round((r.max - r.min) / 10 / step) * step);
    var moves = { ArrowLeft: -step, ArrowDown: -step, ArrowRight: step, ArrowUp: step, PageDown: -page, PageUp: page };
    var value;
    if (event.key in moves) value = r[end] + moves[event.key];
    else if (event.key === 'Home') value = r.min;
    else if (event.key === 'End') value = r.max;
    else return;
    event.preventDefault();
    var low = end === 'to' ? r.from : r.min, high = end === 'from' && slider.options.type === 'double' ? r.to : r.max;
    var decimals = (String(step).split('.')[1] || '').length;
    value = Number(Math.min(high, Math.max(low, r.min + Math.round((value - r.min) / step) * step)).toFixed(decimals));
    if (value === r[end]) return;
    var change = {};
    change[end] = value;
    slider.update(change);
    // The redrawn slider has new handles: name them and keep the focus on this end.
    enhance(input);
    var handle = input.previousElementSibling.querySelector('[data-metaui-end="' + end + '"]');
    if (handle) handle.focus();
  });
  var timer;
  document.addEventListener('DOMContentLoaded', function () {
    new MutationObserver(function (mutations) {
      for (var i = 0; i < mutations.length; i++) {
        var target = mutations[i].target;
        if (target.closest && target.closest('.shiny-input-container')) { clearTimeout(timer); timer = setTimeout(enhanceAll, 0); return; }
      }
    }).observe(document.body, { childList: true, subtree: true });
  });
  $(document).on('shiny:bound shiny:inputchanged', function () { clearTimeout(timer); timer = setTimeout(enhanceAll, 0); });
})(jQuery);

/* Find a study (forest plot): once its page is drawn, the marked study scrolls into view. */
(function ($) {
  'use strict';
  var last = null;
  $(document).on('shiny:value', function (event) {
    if (event.target.id !== 'foreststudies') return;
    setTimeout(function () {
      var found = document.querySelector('#foreststudies .metaui-found');
      var name = found ? found.textContent : null;
      if (found && name !== last) found.scrollIntoView({ block: 'center' });
      last = name;
    }, 50);
  });
})(jQuery);

/* The header's colour menu overrides the system setting through data-theme on the page. The
   choice is applied before the first paint and kept in this browser, where storage is allowed. */
(function () {
  var root = document.documentElement, key = 'metaui-theme';
  function apply(theme) {
    if (theme === 'light' || theme === 'dark') root.setAttribute('data-theme', theme);
    else root.removeAttribute('data-theme');
  }
  try { apply(localStorage.getItem(key)); } catch (e) { /* Storage blocked: system colours. */ }
  document.addEventListener('DOMContentLoaded', function () {
    var menu = document.querySelector('select.metaui-theme');
    if (!menu) return;
    menu.value = root.getAttribute('data-theme') || '';
    menu.addEventListener('change', function () {
      apply(menu.value);
      try { localStorage.setItem(key, menu.value); } catch (e) { /* Applies to this visit only. */ }
    });
  });
})();

/* Plots are drawn on the server, so it is told whether the page is dark: the same rule as the
   dark colours in metaui.css and app-design.css (system setting or data-theme; never for a
   custom-canvas author design or the designer preview). */
(function ($) {
  'use strict';
  var query = window.matchMedia ? window.matchMedia('(prefers-color-scheme: dark)') : null;
  function dark() {
    if (document.querySelector('link[href$="app-design.css"]:not([data-metaui-dark="auto"]), link[href^="metaui-design/"]')) return false;
    var theme = document.documentElement.getAttribute('data-theme');
    if (theme === 'dark' || theme === 'light') return theme === 'dark';
    return !!(query && query.matches);
  }
  function send() { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('metaui_dark', dark()); }
  $(document).on('shiny:connected', send);
  if (query && query.addEventListener) query.addEventListener('change', send);
  new MutationObserver(send).observe(document.documentElement, { attributes: true, attributeFilter: ['data-theme'] });
})(jQuery);

/* A shared link: until the server has applied it, the banner says so, rather than leaving the
   dimmed default results unexplained. The server replaces the text once it takes over. */
document.addEventListener('DOMContentLoaded', function () {
  var query = new URLSearchParams(location.search);
  var banner = document.getElementById('metaui_stale_banner');
  if (!banner || !query.get('metaui')) return;
  var text = document.getElementById('stale_banner');
  if (text && !text.textContent.trim()) text.textContent = 'Applying the linked selection…';
  banner.classList.add('metaui-visible', 'metaui-restoring');
});

/* Pickers: the button names its filter, so a screen reader says "Country: 3 of 34 selected"
   rather than the count alone. Also fixes bootstrap-select's keyboard handling: Enter and Space
   both open a closed picker, and Space toggles the focused option cleanly without polluting
   typeahead keyHistory. */
(function ($) {
  function name(select) {
    var label = select.id && document.getElementById(select.id + '-label');
    var button = $(select).parent().find('button.dropdown-toggle')[0];
    if (!label || !button) return;
    var text = button.querySelector('.filter-option-inner-inner');
    var copy = label.cloneNode(true);
    copy.querySelectorAll('.metaui-range, .metaui-filter-help').forEach(function (el) { el.remove(); });
    button.setAttribute('aria-label', copy.textContent.replace(/\s+/g, ' ').trim() + ': ' + (text ? text.textContent.trim() : ''));
  }
  $(document).on('loaded.bs.select rendered.bs.select changed.bs.select refreshed.bs.select', 'select', function () {
    var select = this; setTimeout(function () { name(select); }, 0);
  });

  function keyState(container) {
    var select = container && container.querySelector('select');
    var sp = select && $(select).data('selectpicker');
    return sp && sp.selectpicker && sp.selectpicker.keydown ? sp.selectpicker.keydown : null;
  }
  function clearHistory(container) {
    var ks = keyState(container);
    if (ks) {
      if (ks.resetKeyHistory && typeof ks.resetKeyHistory.cancel === 'function') ks.resetKeyHistory.cancel();
      else clearTimeout(ks.resetKeyHistory);
      ks.keyHistory = '';
    }
  }
  var swallowSpaceUp = false;
  window.addEventListener('blur', function () { swallowSpaceUp = false; });
  document.addEventListener('keydown', function (event) {
    var key = event.key;
    var isSpace = key === ' ' || key === 'Spacebar' || event.keyCode === 32;
    var isEnter = key === 'Enter' || event.keyCode === 13;
    if (!isSpace && !isEnter) return;
    var target = event.target;
    if (!target || !target.closest) return;
    var container = target.closest('.bootstrap-select');
    if (!container) return;
    // Leave live-search inputs and Select/Deselect All action buttons alone.
    if (target.closest('.bs-searchbox, .bs-actionsbox')) return;

    var toggle = target.closest('button.dropdown-toggle');
    var isOpen = container.classList.contains('open') || container.classList.contains('show');
    var ks = keyState(container);
    var inTypeahead = !!(isSpace && ks && ks.keyHistory && /\S/.test(ks.keyHistory));

    if (toggle) {
      if (isOpen && inTypeahead) return;
      event.preventDefault();
      event.stopImmediatePropagation();
      if (event.repeat) return;
      clearHistory(container);
      if (isSpace) swallowSpaceUp = true;
      $(toggle).trigger('click.bs.dropdown.data-api');
      return;
    }

    if (!isOpen) return;
    var listbox = target.closest('[role="listbox"]');
    if (!listbox) return;
    // If the user is mid-typeahead with non-space characters, let Space be part of the search.
    if (inTypeahead) return;
    event.preventDefault();
    event.stopImmediatePropagation();
    if (event.repeat) return;
    clearHistory(container);
    if (isSpace) swallowSpaceUp = true;

    // Prefer an explicitly focused option link so Space always toggles the element with keyboard focus;
    // otherwise use bootstrap-select's highlighted .active option.
    var active = (target.matches && target.matches('a[role="option"]')) ? target : listbox.querySelector('li.active a, a.active');
    if (active) {
      $(active).trigger('click', true);
      if (container.classList.contains('open') || container.classList.contains('show')) {
        try { listbox.focus({ preventScroll: true }); } catch (e) { listbox.focus(); }
      }
    }
  }, true);

  document.addEventListener('keyup', function (event) {
    if (!swallowSpaceUp) return;
    if (event.key === ' ' || event.key === 'Spacebar' || event.keyCode === 32) {
      swallowSpaceUp = false;
      event.preventDefault();
      event.stopImmediatePropagation();
    }
  }, true);
})(jQuery);

/* Links in notes that open another tab. */
(function ($) {
  'use strict';
  $(document).on('click', '.metaui-tab-link', function (event) {
    event.preventDefault();
    var tab = document.querySelector('.nav-tabs a[data-value="' + this.dataset.tab + '"]');
    if (tab) { $(tab).tab('show'); tab.focus(); window.scrollTo(0, 0); }
  });
})(jQuery);

/* Outlier diagnostics: coordinate-based hit-testing with responsive Option A (right panel) and Option F (in-plot readout + card), plus inline outlier-list details. */
(function ($) {
  'use strict';
  var CUE = '<i class="metaui-cue-dot" aria-hidden="true"></i>';
  var KEYS_HTML = '<span class="metaui-keys-hint">Use <kbd>&#8592;</kbd> <kbd>&#8594;</kbd> to step between effects and <kbd>Esc</kbd> to close.</span>';
  var HELP_A = 'Dots mark effects more than 1.5 interquartile ranges (IQR) beyond the middle 50%. ' + KEYS_HTML;
  var HELP_F = HELP_A;

  var S = {
    data: null,
    layout: 'a',
    sel: null,
    hov: null,
    suppress: false,
    pt: null,
    visited: new Set(),
    dwell: null,
    lastPointerType: 'mouse',
    mouseSeen: false,
    downInsideCard: false,
    downOnDot: false,
    observer: null,
    boundStage: null
  };

  function getEls() {
    var grid = document.getElementById('metaui-outlier-grid');
    var root = grid ? grid.querySelector('.metaui-dist-root') : null;
    var plot = root ? root.querySelector('.metaui-dist-plot') : null;
    var stage = root ? root.querySelector('.metaui-dist-stage') : null;
    var svg = stage ? stage.querySelector('.metaui-dist-svg') : null;
    return {
      grid: grid,
      help: grid ? grid.querySelector('.metaui-outlier-help') : null,
      rcol: document.getElementById('metaui-outlier-rcol'),
      rpanel: document.getElementById('metaui-outlier-rpanel'),
      root: root,
      plot: plot,
      stage: stage,
      svg: svg,
      readout: root ? root.querySelector('.metaui-outlier-readout') : null,
      scard: root ? root.querySelector('.metaui-outlier-stage-card') : null,
      live: root ? root.querySelector('.metaui-dist-live') : null,
      selHalo: svg ? svg.querySelector('.metaui-dist-sel-halo') : null,
      selDot: svg ? svg.querySelector('.metaui-dist-sel-dot') : null,
      selRing: svg ? svg.querySelector('.metaui-dist-sel-ring') : null,
      hovRing: svg ? svg.querySelector('.metaui-dist-hov-ring') : null
    };
  }

  function keyed(el, key, html) {
    if (!el) return false;
    if (el.dataset.key === key) return false;
    el.dataset.key = key;
    el.innerHTML = typeof html === 'function' ? html() : html;
    return true;
  }

  function setShows(el, kind, idx) {
    if (!el) return;
    if (idx == null) {
      delete el.dataset.shows;
      delete el.dataset.kind;
    } else {
      el.dataset.shows = String(idx);
      el.dataset.kind = kind;
    }
  }

  function placeRing(el, pt) {
    if (!el) return;
    if (!pt) {
      el.setAttribute('visibility', 'hidden');
    } else {
      el.setAttribute('cx', pt.x.toFixed(2));
      el.setAttribute('cy', pt.y.toFixed(2));
      el.removeAttribute('visibility');
    }
  }

  function effectiveHover() {
    return S.suppress ? null : S.hov;
  }

  function hit(clientX, clientY, isTouch) {
    var els = getEls();
    if (!S.data || !S.data.n || !els.svg) return null;
    var r = els.svg.getBoundingClientRect();
    if (!r.width || !r.height) return null;
    var inv = S.data.w / r.width;
    var x = (clientX - r.left) * inv;
    var y = (clientY - r.top) * inv;
    var rad = isTouch ? Math.max(6.5, 20 * inv) : 6.5;
    var best = null;
    var bd = rad * rad;
    var pts = S.data.points;
    for (var i = 0; i < pts.length; i++) {
      var dx = pts[i].x - x;
      var dy = pts[i].y - y;
      var q = dx * dx + dy * dy;
      if (q < bd) {
        bd = q;
        best = i;
      }
    }
    return best;
  }

  function cardBodyHTML(d) {
    var eff = d.effect ? '<div class="metaui-det-effect">' + d.effect + '</div>' : '';
    var nStat = d.n ? '<div><dt><i>N</i></dt><dd>' + d.n + '</dd></div>' : '';
    var ref = d.ref_html ? '<div class="metaui-det-ref">' + d.ref_html + '</div>' : '';
    var mods = '';
    if (d.mods && d.mods.length) {
      var rows = [];
      for (var k = 0; k < d.mods.length; k++) {
        rows.push('<div><dt>' + S.data.modKeys[k] + '</dt><dd>' + d.mods[k] + '</dd></div>');
      }
      mods = '<div class="metaui-det-mods"><h5>Moderators</h5><dl class="metaui-mods">' + rows.join('') + '</dl></div>';
    }
    return '<div class="metaui-oc-body metaui-det"><div class="metaui-det-grid">' +
      '<div class="metaui-det-id">' +
        '<div class="metaui-det-study">' + d.study + '</div>' + eff +
        '<dl class="metaui-det-stats">' +
          '<div><dt>' + d.scale_label + '</dt><dd>' + d.es_ci + '</dd></div>' +
          '<div><dt><i>z</i>-score</dt><dd>' + d.z + '</dd></div>' +
          nStat +
        '</dl>' +
      '</div>' +
      ref + mods +
      '</div></div>';
  }

  function cardHTML(i, mode, opts) {
    opts = opts || {};
    var d = S.data.points[i];
    var N = S.data.n;
    var prevLbl = opts.big ? '<span class="metaui-ar">&#8249;</span>Previous' : '&#8249;';
    var nextLbl = opts.big ? 'Next<span class="metaui-ar">&#8250;</span>' : '&#8250;';
    var head;
    if (mode === 'pinned') {
      head = '<div class="metaui-oc-head">' +
        '<span class="metaui-oc-nav">' +
          '<button type="button" class="metaui-oc-btn' + (opts.big ? ' metaui-oc-big' : '') + '" data-act="prev" aria-label="Previous effect" title="Previous effect (\u2190)"' + (i === 0 ? ' disabled' : '') + '>' + prevLbl + '</button>' +
          '<span class="metaui-oc-count"><b>' + (i + 1) + '</b> of ' + N + '</span>' +
          '<button type="button" class="metaui-oc-btn' + (opts.big ? ' metaui-oc-big' : '') + '" data-act="next" aria-label="Next effect" title="Next effect (\u2192)"' + (i === N - 1 ? ' disabled' : '') + '>' + nextLbl + '</button>' +
        '</span>' +
        '<button type="button" class="metaui-oc-btn metaui-oc-close" data-act="close" aria-label="Close details" title="Close (Esc)">\u00d7</button>' +
      '</div>';
    } else {
      head = '<div class="metaui-oc-head metaui-oc-head-preview">' +
        '<span class="metaui-oc-count"><b>Preview</b></span>' +
        '<span class="metaui-oc-cue">' + CUE + (opts.cue || 'Click to pin') + '</span>' +
      '</div>';
    }
    return head + cardBodyHTML(d);
  }

  function touchFirst() {
    if (S.lastPointerType === 'touch') return true;
    return !S.mouseSeen && !!(window.matchMedia && window.matchMedia('(hover: none)').matches);
  }

  // The readout names the effect under the pointer. It never repeats the open card: with no
  // other dot under the pointer it only says what to do next.
  function readoutKey(h, s) {
    return (h != null && h !== s ? 'h' + h : 'i') + '/' + (s != null ? 's' : '-') + '/' + touchFirst();
  }

  function readoutHTML(h, s) {
    var touch = touchFirst();
    if (h == null || h === s) {
      var idle;
      if (s == null) idle = touch ? 'Tap a dot to open its details below.' : 'Hover over a dot to preview it, or click to open its details below.';
      else idle = touch ? 'Tap another dot to switch to it.' : 'Hover over another dot to preview it, or click to switch.';
      return '<div class="metaui-lb metaui-lb-idle">' + idle + '</div>';
    }
    var d = S.data.points[h];
    var cue = CUE + (s == null
      ? (touch ? 'Tap to open its details' : 'Click to open its details')
      : (touch ? 'Tap to switch to this effect' : 'Click to switch to this effect'));
    return '<div class="metaui-lb">' +
      '<div class="metaui-lb-top">' +
        '<span class="metaui-lb-study">' + d.study + '</span>' +
        '<span class="metaui-lb-stat">' + d.stat + '</span>' +
        '<span class="metaui-lb-cue">' + cue + '</span>' +
      '</div>' +
      (d.effect ? '<div class="metaui-lb-effect">' + d.effect + '</div>' : '') +
    '</div>';
  }

  function inlineCardHTML(i) {
    var d = S.data.points[i];
    return '<div class="metaui-ocard metaui-ocard-inline" data-inline-idx="' + i + '">' +
      '<div class="metaui-oc-head">' +
        '<span class="metaui-oc-count"><b>' + (i + 1) + '</b> of ' + S.data.n + '</span>' +
        '<button type="button" class="metaui-oc-btn metaui-oc-close" data-inline-close="1" aria-label="Close details" title="Close (Esc)">\u00d7</button>' +
      '</div>' +
      cardBodyHTML(d) +
    '</div>';
  }

  function computeLayout(els) {
    if (!els.grid) return 'f';
    var col = els.grid.closest('.col-sm-9') || els.grid.parentElement;
    var avail = 0;
    if (col) {
      var cs = window.getComputedStyle(col);
      avail = col.clientWidth - (parseFloat(cs.paddingLeft) || 0) - (parseFloat(cs.paddingRight) || 0);
    }
    if (avail <= 0) avail = window.innerWidth >= 1360 ? 1052 : 760;
    return avail >= 1010 ? 'a' : 'f';
  }

  function updateLayout() {
    var els = getEls();
    if (!els.grid) return;
    var hasOut = !!(S.data && S.data.n > 0);
    els.grid.dataset.hasOutliers = hasOut ? '1' : '0';
    var nextLayout = hasOut ? computeLayout(els) : 'f';
    var changed = nextLayout !== S.layout;
    S.layout = nextLayout;
    els.grid.dataset.layout = nextLayout;
    if (els.help) {
      els.help.hidden = !hasOut;
      if (hasOut) {
        var wantHelp = nextLayout === 'a' ? HELP_A : HELP_F;
        if (els.help.dataset.layoutHelp !== nextLayout) {
          els.help.dataset.layoutHelp = nextLayout;
          els.help.innerHTML = wantHelp;
        }
      }
    }
    if (!hasOut || !els.root) {
      if (els.rpanel) { els.rpanel.hidden = true; setShows(els.rpanel, null, null); }
      return;
    }
    if (nextLayout === 'a') {
      if (els.plot) els.plot.style.minHeight = '';
      if (els.readout) { els.readout.hidden = true; setShows(els.readout, null, null); }
      if (els.scard) { els.scard.hidden = true; delete els.scard.dataset.key; setShows(els.scard, null, null); }
      if (els.rcol && els.rcol.offsetParent !== null) {
        var rtop = Math.max(8, els.rcol.getBoundingClientRect().top);
        document.documentElement.style.setProperty('--metaui-rcol-h', Math.max(260, window.innerHeight - rtop - 10) + 'px');
      }
    } else {
      if (els.rpanel) { els.rpanel.hidden = true; delete els.rpanel.dataset.key; setShows(els.rpanel, null, null); }
      if (els.svg && els.plot) {
        var sr = els.svg.getBoundingClientRect();
        if (sr.width > 0) {
          var scale = sr.width / S.data.w;
          var stageTop = els.stage ? els.stage.offsetTop : 0;
          var cardOffset = Math.round((S.data.stripY + 30) * scale);
          var cardTop = stageTop + cardOffset;
          if (els.scard) {
            els.scard.style.top = cardTop + 'px';
            els.scard.style.minHeight = Math.max(120, Math.round(sr.height) - cardOffset) + 'px';
            if (!els.scard.hidden) {
              var needed = Math.ceil(Math.max(stageTop + sr.height, cardTop + els.scard.offsetHeight + 6));
              els.plot.style.minHeight = needed + 'px';
            } else {
              els.plot.style.minHeight = '';
            }
          }
        }
      }
    }
    if (changed) render();
  }

  function render() {
    var els = getEls();
    if (!S.data || !S.data.n || !els.root || !els.svg) return;
    var h = effectiveHover();
    var s = S.sel;
    var pts = S.data.points;
    var dots = els.svg.querySelectorAll('.metaui-dist-dots .metaui-dist-dot');
    for (var i = 0; i < dots.length; i++) {
      dots[i].classList.toggle('is-visited', S.visited.has(i) && i !== s);
      if (i === s) dots[i].setAttribute('visibility', 'hidden');
      else dots[i].removeAttribute('visibility');
    }
    placeRing(els.selHalo, s != null ? pts[s] : null);
    placeRing(els.selDot, s != null ? pts[s] : null);
    placeRing(els.selRing, s != null ? pts[s] : null);
    placeRing(els.hovRing, h != null ? pts[h] : null);
    if (els.stage) els.stage.classList.toggle('on-dot', S.hov != null);
    els.root.classList.toggle('has-sel', s != null);

    if (S.layout === 'a') {
      if (els.rpanel) {
        els.rpanel.hidden = false;
        if (h != null && h !== s) {
          var cue = s != null ? 'Click the dot to switch from ' + (s + 1) + ' of ' + S.data.n : '';
          keyed(els.rpanel, 'pv' + h + '/' + s, function () { return cardHTML(h, 'preview', { cue: cue }); });
          els.rpanel.className = 'metaui-ocard metaui-ocard-preview';
          setShows(els.rpanel, 'hover', h);
        } else if (s != null) {
          keyed(els.rpanel, 'pin' + s, function () { return cardHTML(s, 'pinned'); });
          els.rpanel.className = 'metaui-ocard';
          setShows(els.rpanel, 'pinned', s);
        } else {
          keyed(els.rpanel, 'idle/' + S.data.n, function () {
            return '<div class="metaui-oc-head"><span class="metaui-oc-count"><b>' + S.data.n +
              (S.data.n === 1 ? ' effect' : ' effects') + '</b> beyond 1.5 IQR</span></div>' +
              '<div class="metaui-idle-body">' +
                '<p><b>Hover over a dot</b> to preview its details, or ' + CUE + '<b>click</b> to keep it open.</p>' +
              '</div>';
          });
          els.rpanel.className = 'metaui-ocard metaui-ocard-idle';
          setShows(els.rpanel, null, null);
        }
      }
      if (els.readout) { els.readout.hidden = true; setShows(els.readout, null, null); }
      if (els.scard) { els.scard.hidden = true; delete els.scard.dataset.key; setShows(els.scard, null, null); }
    } else {
      if (els.rpanel) { els.rpanel.hidden = true; setShows(els.rpanel, null, null); }
      if (els.readout) {
        var named = h != null && h !== s;
        keyed(els.readout, readoutKey(h, s), function () { return readoutHTML(h, s); });
        els.readout.hidden = false;
        els.readout.classList.toggle('is-effect', named);
        setShows(els.readout, named ? 'hover' : null, named ? h : null);
      }
      if (els.scard) {
        if (s != null) {
          keyed(els.scard, 'pin' + s, function () { return cardHTML(s, 'pinned', { big: true }); });
          els.scard.hidden = false;
          setShows(els.scard, 'pinned', s);
        } else {
          els.scard.hidden = true;
          delete els.scard.dataset.key;
          setShows(els.scard, null, null);
        }
      }
    }

  }

  function announce(idx) {
    var els = getEls();
    if (!els.live || !S.data || idx == null || !S.data.points[idx]) return;
    els.live.textContent = 'Effect ' + (idx + 1) + ' of ' + S.data.n + ': ' + S.data.points[idx].summary;
  }

  function select(i, via) {
    if (!S.data || i == null || i < 0 || i >= S.data.n) return;
    S.sel = i;
    S.visited.add(i);
    S.suppress = via === 'key';
    if (via !== 'key' && document.activeElement && document.activeElement.id === 'metaui-dist-plot') {
      document.activeElement.blur();
    }
    render();
    updateLayout();
    if (via === 'touch') revealCard();
    announce(i);
  }

  // After a tap on a phone the in-place card can open below the fold: scroll so the readout,
  // the dots and the top of the card are all on screen. Mouse clicks never scroll, so the
  // dots stay under the pointer.
  function revealCard() {
    var els = getEls();
    if (S.layout !== 'f' || !els.scard || els.scard.hidden || !els.plot) return;
    var cr = els.scard.getBoundingClientRect();
    if (cr.bottom <= window.innerHeight) return;
    var pr = els.plot.getBoundingClientRect();
    var by = Math.min(pr.top - 8, cr.top - 8);
    if (by > 0) window.scrollBy({ top: by, behavior: 'smooth' });
  }

  function closeDetails(restoreFocus) {
    if (S.sel == null) return;
    S.sel = null;
    S.suppress = !!restoreFocus;
    clearTimeout(S.dwell);
    render();
    updateLayout();
    if (restoreFocus) {
      var els = getEls();
      if (els.plot) els.plot.focus({ preventScroll: true });
    }
  }

  function step(delta) {
    if (!S.data || !S.data.n) return;
    if (S.sel == null) {
      var h = effectiveHover();
      select(h != null ? h : (delta > 0 ? 0 : S.data.n - 1), 'key');
      return;
    }
    var next = S.sel + delta;
    if (next >= 0 && next < S.data.n) select(next, 'key');
  }

  function setHover(i) {
    if (S.suppress && i === S.hov) return;
    if (S.hov === i && !S.suppress) return;
    S.hov = i;
    S.suppress = false;
    clearTimeout(S.dwell);
    if (S.layout === 'a' && i != null) {
      S.dwell = setTimeout(function () {
        if (S.hov === i && S.data && i < S.data.n) {
          S.visited.add(i);
          render();
        }
      }, 900);
    }
    render();
  }

  function recheckPointer() {
    if (!S.pt) return;
    var els = getEls();
    if (!els.stage || els.stage.closest('.metaui-pane-loading')) return;
    var t = document.elementFromPoint(S.pt[0], S.pt[1]);
    var inside = t && els.stage.contains(t) && !(t.closest && t.closest('[data-card]'));
    setHover(inside ? hit(S.pt[0], S.pt[1], false) : null);
  }

  function bindStage(stage) {
    if (!stage || S.boundStage === stage) return;
    S.boundStage = stage;
    stage.addEventListener('pointermove', function (e) {
      if (e.pointerType === 'touch' || stage.closest('.metaui-pane-loading')) return;
      S.lastPointerType = e.pointerType || 'mouse';
      if (S.lastPointerType === 'mouse') S.mouseSeen = true;
      S.pt = [e.clientX, e.clientY];
      setHover(hit(e.clientX, e.clientY, false));
    });
    stage.addEventListener('pointerdown', function (e) {
      if (stage.closest('.metaui-pane-loading')) return;
      var isTouch = e.pointerType === 'touch';
      S.lastPointerType = e.pointerType || 'mouse';
      S.pt = [e.clientX, e.clientY];
      var idx = hit(e.clientX, e.clientY, isTouch);
      S.downOnDot = idx != null;
      setHover(idx);
    });
    stage.addEventListener('pointerleave', function (e) {
      if (e.pointerType === 'touch') return;
      S.pt = null;
      setHover(null);
    });
    stage.addEventListener('click', function (e) {
      if (stage.closest('.metaui-pane-loading')) return;
      var isTouch = S.lastPointerType === 'touch';
      var idx = hit(e.clientX, e.clientY, isTouch);
      if (idx != null) {
        if (isTouch) {
          S.hov = idx;
          S.suppress = false;
        } else {
          setHover(idx);
        }
        select(idx, isTouch ? 'touch' : 'mouse');
      } else if (S.sel != null) {
        setHover(null);
        closeDetails(false);
      }
    });
  }

  function initWidget() {
    var els = getEls();
    if (els.stage && S.boundStage === els.stage && S.data) {
      updateLayout();
      render();
      updateLayout();
      return;
    }
    clearTimeout(S.dwell);
    S.sel = null;
    S.hov = null;
    S.suppress = false;
    S.pt = null;
    S.visited.clear();
    S.data = null;
    if (els.root) {
      var scriptEl = els.root.querySelector('.metaui-outlier-data');
      if (scriptEl) {
        try { S.data = JSON.parse(scriptEl.textContent); } catch (e) { S.data = null; }
      }
      if (els.stage) bindStage(els.stage);
    }
    updateLayout();
    render();
    updateLayout();
  }

  function observeViolin() {
    var host = document.getElementById('violin');
    if (!host || S.observer) return;
    S.observer = new MutationObserver(function () {
      initWidget();
    });
    S.observer.observe(host, { childList: true });
  }

  // Ensure moving directly onto the right panel immediately restores the pinned effect.
  document.addEventListener('pointerenter', function (e) {
    if (e.target && e.target.id === 'metaui-outlier-rpanel' && S.hov != null) {
      S.pt = null;
      setHover(null);
    }
  }, true);

  document.addEventListener('pointerdown', function (e) {
    var t = e.target;
    S.downInsideCard = !!(t && t.closest && t.closest('[data-card]'));
    if (!t || !t.closest || !t.closest('.metaui-dist-stage')) S.downOnDot = false;
  }, true);

  // Card action buttons (prev, next, close) and click-away closing.
  document.addEventListener('click', function (e) {
    var t = e.target;
    if (!t || !t.closest) return;

    var inlineClose = t.closest('[data-inline-close]');
    if (inlineClose) {
      var inlineRow = inlineClose.closest('tr.metaui-outlier-inline-row');
      if (inlineRow) {
        var prevRow = inlineRow.previousElementSibling;
        inlineRow.remove();
        if (prevRow) {
          var btn = prevRow.querySelector('.metaui-outlier-detail-btn');
          if (btn) {
            btn.setAttribute('aria-expanded', 'false');
            btn.textContent = 'Details';
            btn.focus({ preventScroll: true });
          }
        }
      }
      return;
    }

    var actBtn = t.closest('[data-card] [data-act]');
    if (actBtn) {
      var act = actBtn.dataset.act;
      if (act === 'prev') step(-1);
      else if (act === 'next') step(1);
      else if (act === 'close') closeDetails(true);
      if (act === 'prev' || act === 'next') {
        if (S.lastPointerType === 'touch') S.hov = null;
        S.suppress = false;
        render();
        updateLayout();
        var pinned = document.querySelector('[data-kind="pinned"] [data-act="' + act + '"]:not(:disabled)') ||
          document.querySelector('[data-kind="pinned"] [data-act]:not(:disabled)');
        if (pinned) pinned.focus({ preventScroll: true });
      }
      return;
    }

    // Inline row toggle inside the expandable outlier list (zero scroll jump).
    var detailBtn = t.closest('.metaui-outlier-detail-btn');
    if (detailBtn) {
      e.preventDefault();
      var idx = Number(detailBtn.getAttribute('data-outlier-idx'));
      var row = detailBtn.closest('tr');
      if (row && S.data && S.data.points && S.data.points[idx]) {
        var nextRow = row.nextElementSibling;
        if (nextRow && nextRow.classList.contains('metaui-outlier-inline-row')) {
          nextRow.remove();
          detailBtn.setAttribute('aria-expanded', 'false');
          detailBtn.textContent = 'Details';
        } else {
          var cols = row.children.length || 6;
          var tr = document.createElement('tr');
          tr.className = 'metaui-outlier-inline-row';
          var td = document.createElement('td');
          td.colSpan = cols;
          td.innerHTML = inlineCardHTML(idx);
          tr.appendChild(td);
          row.parentNode.insertBefore(tr, row.nextSibling);
          detailBtn.setAttribute('aria-expanded', 'true');
          detailBtn.textContent = 'Hide';
        }
      }
      if (S.sel != null) closeDetails(false);
      return;
    }

    // Click-away: any click outside a pinned card and not on a dot closes/unpins.
    if (S.sel != null && !S.downInsideCard && !t.closest('[data-card]') && !t.closest('.metaui-dist-stage')) {
      closeDetails(false);
    }
  });

  // Keyboard stepping on the single focusable plot stop and while pinned.
  document.addEventListener('keydown', function (e) {
    if (e.altKey || e.ctrlKey || e.metaKey) return;
    var t = e.target;
    if (!t) return;
    var tag = t.tagName;
    if (tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT' || t.isContentEditable) return;

    if (e.key === 'Escape') {
      var inlineRow = t.closest && t.closest('tr.metaui-outlier-inline-row');
      if (inlineRow) {
        e.preventDefault();
        var prevRow = inlineRow.previousElementSibling;
        inlineRow.remove();
        if (prevRow) {
          var btn = prevRow.querySelector('.metaui-outlier-detail-btn');
          if (btn) {
            btn.setAttribute('aria-expanded', 'false');
            btn.textContent = 'Details';
            btn.focus({ preventScroll: true });
          }
        }
        return;
      }
      if (S.sel != null) {
        e.preventDefault();
        closeDetails(true);
      }
      return;
    }

    var els = getEls();
    if (!els.grid || els.grid.offsetParent === null || !S.data || !S.data.n) return;
    var onPlot = els.plot && (t === els.plot || els.plot.contains(t));
    var onPanel = els.rpanel && els.rpanel.contains(t);
    var onWidget = onPlot || onPanel;
    var onBodyPinned = S.sel != null && (t === document.body || t === document.documentElement);
    if (!onWidget && !onBodyPinned) return;

    if (e.key === 'ArrowRight') {
      e.preventDefault();
      step(1);
    } else if (e.key === 'ArrowLeft') {
      e.preventDefault();
      step(-1);
    } else if (onWidget && e.key === 'ArrowDown') {
      e.preventDefault();
      step(1);
    } else if (onWidget && e.key === 'ArrowUp') {
      e.preventDefault();
      step(-1);
    } else if (onWidget && e.key === 'Home') {
      e.preventDefault();
      select(0, 'key');
    } else if (onWidget && e.key === 'End') {
      e.preventDefault();
      select(S.data.n - 1, 'key');
    } else if ((e.key === 'Enter' || e.key === ' ') && t === els.plot) {
      e.preventDefault();
      select(S.sel != null ? S.sel : (S.hov != null ? S.hov : 0), 'key');
    }
  });

  window.addEventListener('scroll', function () {
    recheckPointer();
    updateLayout();
  }, { passive: true });
  window.addEventListener('resize', function () {
    var els = getEls();
    if (!els.grid || els.grid.offsetParent === null) return;
    updateLayout();
    render();
    updateLayout();
  });

  $(document).on('shiny:value', function (event) {
    if (event.name === 'violin') {
      observeViolin();
      setTimeout(initWidget, 0);
    }
  });
  $(document).on('shown.bs.tab', function () {
    observeViolin();
    var els = getEls();
    if (els.stage && S.boundStage !== els.stage) initWidget();
    else { updateLayout(); render(); updateLayout(); }
  });
  $(function () {
    observeViolin();
    initWidget();
  });
})(jQuery);

// metaUI static-hosting bridge, appended to www/metaui.js by export_static(). GPL-3-or-later.
// Static hosting (shinylive): the app runs in a same-origin iframe whose URL lacks
// the page's query string. Mirror selection links between the page and the app.
// Inert when the app is served by a Shiny server.
(function () {
  if (window.parent === window || !/\/app_[^/]+\/$/.test(location.pathname)) return;
  var page;
  try { page = window.parent.location; page.search; } catch (e) { return; }
  // Restore: hand the page's ?metaui= query to Shiny before it connects.
  if (!location.search && /[?&]metaui=[^&]/.test(page.search))
    history.replaceState(null, '', location.pathname + page.search);
  // Publish: updateQueryString() changes the iframe URL; copy it to the page.
  ['replaceState', 'pushState'].forEach(function (method) {
    var original = history[method].bind(history);
    history[method] = function (state, title, url) {
      original(state, title, url);
      try { window.parent.history.replaceState(null, '', page.pathname + location.search + page.hash); } catch (e) {}
    };
  });
  // Share links are relative ("?metaui=..."); point them at the page, not the iframe.
  function fixLinks() {
    document.querySelectorAll('.metaui-share a[href^="?"]').forEach(function (a) {
      a.href = page.origin + page.pathname + a.getAttribute('href');
      a.target = '_top';
    });
  }
  // Downloads: fetch through the service worker and save a blob, rather than relying
  // on the browser to route an <a download> navigation through the service worker.
  document.addEventListener('click', function (event) {
    var link = event.target.closest && event.target.closest('a.shiny-download-link');
    if (!link || link.classList.contains('disabled')) return;
    event.preventDefault(); event.stopImmediatePropagation();
    fetch(link.href).then(function (response) {
      if (!response.ok) throw new Error('HTTP ' + response.status);
      var header = response.headers.get('Content-Disposition') || '';
      var extended = /filename\*=UTF-8''"?([^";]+)"?/i.exec(header);
      var match = extended || /filename="?([^";]+)"?/i.exec(header);
      var filename = match ? match[1] : 'download';
      if (extended) {
        try { filename = decodeURIComponent(filename); } catch (e) { /* Keep the raw name. */ }
      }
      return response.blob().then(function (blob) {
        var a = document.createElement('a');
        a.href = URL.createObjectURL(blob);
        a.download = filename;
        document.body.appendChild(a); a.click(); a.remove();
        setTimeout(function () { URL.revokeObjectURL(a.href); }, 60000);
      });
    }).catch(function (error) { alert('Download failed: ' + error.message); });
  }, true);
  document.addEventListener('DOMContentLoaded', function () {
    new MutationObserver(fixLinks).observe(document.body, {childList: true, subtree: true});
  });
})();

// Complete the initial analysis behind the export-time Summary before hand-over.
(function () {
  if (window.parent === window || !/\/app_[^/]+\/$/.test(location.pathname)) return;
  try { if (!window.parent.metauiPrecomputed) return; } catch (e) { return; }
  var touched = false, started = false, connected = false;
  var timeout = Number(document.documentElement.dataset.metauiStartupTimeout) || 180000;
  try { timeout = Number(window.parent.document.documentElement.dataset.metauiStartupTimeout) || timeout; } catch (e) {}
  function handover() {
    clearInterval(timer); clearTimeout(deadline);
    window.parent.postMessage('metaui-live-ready', location.origin);
  }
  var deadline = setTimeout(function () {
    clearInterval(timer);
    if (connected) handover();
    else window.parent.postMessage('metaui-startup-failed', location.origin);
  }, timeout);
  ['pointerdown', 'keydown', 'input', 'change'].forEach(function (type) {
    document.addEventListener(type, function (event) { if (event.isTrusted) touched = true; }, true);
  });
  var timer = setInterval(function () {
    var app = window.Shiny && Shiny.shinyapp, go = document.getElementById('go');
    if (!app || !app.isConnected() || !go || go.disabled ||
        !app.$inputValues || !Array.isArray(app.$inputValues.outliers_z_scores)) return;
    connected = true;
    var selection = new URLSearchParams(location.search);
    if (!started) {
      started = true;
      if (touched || app.$inputValues.uploadData ||
          selection.has('metaui')) {
        handover(); return;
      }
      // Apps that analyze on load have usually started already; the wait below covers both.
      if (!((app.$inputValues.go || app.$inputValues['go:shiny.action']) > 0)) go.click();
    }
    // Validation messages ("No analysis yet") are expected before the first result.
    if (document.querySelector('.shiny-output-error:not(.shiny-output-error-validation)') &&
        !document.documentElement.classList.contains('shiny-busy')) { handover(); return; }
    var table = document.getElementById('effectestimate');
    var primary = document.getElementById('primary_estimate');
    if (table && table.textContent.trim() && primary && primary.textContent.trim() &&
        !document.documentElement.classList.contains('shiny-busy')) {
      handover();
    }
  }, 100);
})();

