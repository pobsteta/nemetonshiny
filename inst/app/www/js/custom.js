/**
 * nemetonApp Custom JavaScript
 * Accessibility and UX enhancements
 */

(function() {
  'use strict';

  // ============================================================
  // Keyboard Navigation
  // ============================================================

  /**
   * Add keyboard navigation support for custom elements
   */
  function initKeyboardNavigation() {
    // Make map parcels keyboard accessible
    document.addEventListener('keydown', function(e) {
      // Enter or Space to select focused parcel
      if ((e.key === 'Enter' || e.key === ' ') && e.target.classList.contains('leaflet-interactive')) {
        e.preventDefault();
        e.target.click();
      }

      // Escape to close modals
      if (e.key === 'Escape') {
        const modal = document.querySelector('.modal.show');
        if (modal) {
          const closeBtn = modal.querySelector('[data-bs-dismiss="modal"]');
          if (closeBtn) closeBtn.click();
        }
      }
    });
  }


  // ============================================================
  // Focus Management
  // ============================================================

  /**
   * Trap focus within modals for accessibility
   */
  function initFocusTrap() {
    var focusables = function(modal) {
      return modal.querySelectorAll(
        'button, [href], input, select, textarea, [tabindex]:not([tabindex="-1"])'
      );
    };
    document.addEventListener('shown.bs.modal', function(e) {
      var els = focusables(e.target);
      if (els.length > 0) els[0].focus();
    });
    // UN SEUL ecouteur, delegue : en rattacher un a la modale a chaque
    // ouverture les empilait (N ouvertures = N traitements par touche).
    // Les elements focalisables sont relus a chaque frappe (contenu dynamique).
    document.addEventListener('keydown', function(e) {
      if (e.key !== 'Tab') return;
      var modal = document.querySelector('.modal.show');
      if (!modal) return;
      var els = focusables(modal);
      if (els.length === 0) return;
      var first = els[0], last = els[els.length - 1];
      if (e.shiftKey && document.activeElement === first) {
        e.preventDefault();
        last.focus();
      } else if (!e.shiftKey && document.activeElement === last) {
        e.preventDefault();
        first.focus();
      }
    });
  }


  // ============================================================
  // Touch Support
  // ============================================================

  /**
   * Enhance touch interactions for tablet use
   */
  function initTouchSupport() {
    // Detect touch device
    const isTouchDevice = 'ontouchstart' in window || navigator.maxTouchPoints > 0;

    if (isTouchDevice) {
      document.body.classList.add('touch-device');

      // Increase hit areas on touch devices
      document.querySelectorAll('.btn-sm').forEach(function(btn) {
        btn.style.minHeight = '44px';
        btn.style.minWidth = '44px';
      });
    }
  }


  // ============================================================
  // Form Validation
  // ============================================================

  /**
   * Real-time form validation feedback
   */
  function initFormValidation() {
    // Project name validation
    const projectNameInput = document.querySelector('[id$="-project_name"]');
    // Rappele a chaque `shiny:value` : sans garde, un ecouteur de plus a
    // chaque mise a jour d'une sortie.
    if (projectNameInput && !projectNameInput.dataset.nemetonValidation) {
      projectNameInput.dataset.nemetonValidation = '1';
      projectNameInput.addEventListener('input', function() {
        const value = this.value.trim();
        const isValid = value.length > 0 && value.length <= 100;

        this.classList.toggle('is-valid', isValid && value.length > 0);
        this.classList.toggle('is-invalid', !isValid && value.length > 0);
      });
    }
  }


  // ============================================================
  // Basemap Toggle
  // ============================================================

  // ============================================================
  // Leaflet invalidateSize — force a hidden map to redetect
  // its container dimensions once the tab becomes visible.
  // ============================================================
  Shiny.addCustomMessageHandler('leafletInvalidateSize', function(data) {
    var widget = HTMLWidgets.find('#' + data.id);
    if (widget && widget.getMap) {
      var map = widget.getMap();
      if (map) {
        setTimeout(function() { map.invalidateSize(true); }, 50);
      }
    }
  });


  // ============================================================
  // Clear drawn items from a leaflet.draw layer on a leaflet map.
  // Conservative: only touches the draw control's featureGroup and
  // the R-leaflet layerManager's 'draw' group. Never walks all layers
  // (which previously removed managed overlays like UGF polygons).
  // ============================================================
  Shiny.addCustomMessageHandler('leafletClearDrawn', function(data) {
    var widget = HTMLWidgets.find('#' + data.id);
    if (!widget || !widget.getMap) {
      console.warn('[leafletClearDrawn] widget not found for #' + data.id);
      return;
    }
    var map = widget.getMap();
    if (!map) {
      console.warn('[leafletClearDrawn] map not available');
      return;
    }

    var removed = 0;

    // APPROACH 1 — TARGETED COLOR MATCH. Our draw toolbar uses two
    // specific stroke colors (#FF0000 polyline, #FF4500 polygon). Any
    // L.Path with those colors is necessarily a drawn shape — managed
    // overlays get profile colors which never match these literals.
    // Runs FIRST so we don't depend on internal leaflet.draw APIs.
    map.eachLayer(function(layer) {
      if (!(layer instanceof L.Path)) return;
      var col = layer.options && layer.options.color;
      if (col === '#FF0000' || col === '#FF4500') {
        try { map.removeLayer(layer); removed++; } catch (e) {}
      }
    });

    // APPROACH 2 — leaflet.draw handler API (same as the "Delete layers"
    // → "Clear All" → "Save" UI sequence).
    function runDeleteHandler(control) {
      try {
        var toolbar = control && control._toolbars && control._toolbars.edit;
        if (!toolbar || !toolbar._modes || !toolbar._modes.remove) return;
        var handler = toolbar._modes.remove.handler;
        if (!handler) return;
        handler.enable();
        if (typeof handler.removeAllLayers === 'function') {
          handler.removeAllLayers();
        }
        handler.disable();
      } catch (e) {}
    }
    runDeleteHandler(map.drawControl);

    // APPROACH 3 — clear the named FeatureGroup and the edit featureGroup.
    if (widget.layerManager &&
        typeof widget.layerManager.getLayerGroup === 'function') {
      ['Dessin', 'draw'].forEach(function(name) {
        try {
          var fg = widget.layerManager.getLayerGroup(name, false);
          if (fg && typeof fg.clearLayers === 'function') fg.clearLayers();
        } catch (e) {}
      });
    }
    if (map.drawControl && map.drawControl.options &&
        map.drawControl.options.edit && map.drawControl.options.edit.featureGroup) {
      try { map.drawControl.options.edit.featureGroup.clearLayers(); } catch (e) {}
    }

    console.log('[leafletClearDrawn] removed ' + removed + ' drawn shape(s) by color match');
  });


  // ============================================================
  // Announcements for Screen Readers
  // ============================================================

  /**
   * Create a live region for screen reader announcements
   */
  function initLiveRegion() {
    if (document.getElementById('sr-announcer')) return;

    const announcer = document.createElement('div');
    announcer.id = 'sr-announcer';
    announcer.setAttribute('role', 'status');
    announcer.setAttribute('aria-live', 'polite');
    announcer.setAttribute('aria-atomic', 'true');
    announcer.className = 'visually-hidden';
    document.body.appendChild(announcer);
  }

  /**
   * Announce a message to screen readers
   * @param {string} message - Message to announce
   */
  window.announceToScreenReader = function(message) {
    const announcer = document.getElementById('sr-announcer');
    if (announcer) {
      announcer.textContent = '';
      setTimeout(function() {
        announcer.textContent = message;
      }, 100);
    }
  };


  // ============================================================
  // Selection Counter
  // ============================================================

  /**
   * Update selection counter display
   */
  // Signal " page prete " pour la page qui a ouvert l'app (VICTOR,
  // window.open). Le serveur l'envoie quand le lien profond est applique ; on
  // attend que Shiny soit au repos de facon STABLE (~1 s, pour absorber les
  // rendus en cascade) avant de poster. Rien sans opener ; jamais d'origine
  // "*" (l'origine cible vient du serveur, NEMETON_VICTOR_ORIGIN).
  // Etat suivi par les EVENEMENTS Shiny (la classe `.shiny-busy` de <html>
  // est retiree par initBusyVisibility() plus bas). Les cycles busy/idle seuls
  // ne suffisent pas : les sondages periodiques de l'app (reactivePoll,
  // invalidateLater) en produisent sans cesse, de quelques ms et sans rien
  // rendre. " Calme " = Shiny au repos ET aucune sortie recalculee depuis 1 s ;
  // un calcul long garde busy a vrai et retient donc le signal.
  var nemetonPretEnvoye = false;
  var nemetonShinyOccupe = false;
  var nemetonDerniereActivite = Date.now();
  $(document).on('shiny:busy', function() { nemetonShinyOccupe = true; });
  $(document).on('shiny:idle', function() { nemetonShinyOccupe = false; });
  $(document).on('shiny:recalculating shiny:value shiny:outputinvalidated shiny:error',
    function() { nemetonDerniereActivite = Date.now(); });
  Shiny.addCustomMessageHandler('nemeton_pret', function(data) {
    if (nemetonPretEnvoye || !data || !data.origin) return;
    var opener = null;
    try { opener = window.opener; } catch (e) { opener = null; }
    if (!opener) return;
    nemetonPretEnvoye = true;
    var poster = function() {
      try {
        opener.postMessage({
          source: 'nemetonshiny', type: data.type,
          project: data.project || '', tab: data.tab || ''
        }, data.origin);
      } catch (e) { /* opener ferme ou d'une autre origine */ }
    };
    if (data.type !== 'ready') { poster(); return; }
    // Le message arrive pendant le flush du serveur : on part de " occupe ".
    nemetonDerniereActivite = Date.now();
    var debut = Date.now();
    var timer = setInterval(function() {
      var calme = !nemetonShinyOccupe && Date.now() - nemetonDerniereActivite >= 1000;
      // Repos et aucune sortie rendue depuis 1 s, ou plafond de 2 min.
      if (calme || Date.now() - debut >= 120000) { clearInterval(timer); poster(); }
    }, 250);
  });

  // Le serveur envoie `announceSelection` avec un message deja traduit ; le
  // handler ecoutait `updateSelectionCount`, que personne n'envoyait.
  Shiny.addCustomMessageHandler('announceSelection', function(data) {
    if (data && data.message) window.announceToScreenReader(data.message);
  });

  /**
   * Update selection summary directly in the DOM (no renderUI round-trip).
   * This avoids Shiny busy state on every parcel click.
   */
  Shiny.addCustomMessageHandler('updateSelectionSummary', function(data) {
    var container = document.getElementById(data.containerId);
    var textEl = document.getElementById(data.textId);
    var areaEl = document.getElementById(data.areaId);
    if (!container || !textEl) return;

    if (data.count === 0) {
      container.className = 'text-muted';
      textEl.textContent = data.emptyLabel;
      if (areaEl) areaEl.textContent = '';
    } else {
      var cls = data.atLimit ? 'text-warning' : 'text-success';
      container.className = 'd-flex justify-content-between align-items-center ' + cls;
      var icon = data.atLimit ? '\u26A0' : '\u2714';
      textEl.textContent = icon + ' ' + data.count + ' / ' + data.max + ' ' + data.selectedLabel;
      if (areaEl) {
        areaEl.textContent = data.areaText;
      }
    }
  });


  // ============================================================
  // Progress Updates
  // ============================================================

  /**
   * Handle progress bar updates (generic)
   */
  Shiny.addCustomMessageHandler('updateProgress', function(data) {
    const progress = data.progress;
    const message = data.message;

    // Update progress bar
    const progressBar = document.querySelector('.progress-bar');
    if (progressBar) {
      progressBar.style.width = progress + '%';
      progressBar.textContent = progress + '%';
      progressBar.setAttribute('aria-valuenow', progress);
    }

    // Announce significant progress to screen readers
    if (progress === 25 || progress === 50 || progress === 75 || progress === 100) {
      window.announceToScreenReader(message);
    }
  });

  /**
   * Handle progress bar updates with specific element IDs
   */
  Shiny.addCustomMessageHandler('updateProgressBar', function(data) {
    const barId = data.barId;
    const percentId = data.percentId;
    const percent = data.percent;

    // Update progress bar width
    const progressBar = document.getElementById(barId);
    if (progressBar) {
      progressBar.style.width = percent + '%';
      progressBar.setAttribute('aria-valuenow', percent);
    }

    // Update percentage text
    const percentEl = document.getElementById(percentId);
    if (percentEl) {
      percentEl.textContent = percent + '%';
    }

    // Announce significant progress to screen readers
    if (percent === 25 || percent === 50 || percent === 75 || percent === 100) {
      window.announceToScreenReader('Progression: ' + percent + '%');
    }
  });

  /**
   * Handle text updates for specific elements
   */
  /**
   * Client-side elapsed time timer.
   * Avoids server-side invalidateLater(1000) which causes reactive flush flicker.
   */
  var _elapsedTimer = null;
  Shiny.addCustomMessageHandler('startElapsedTimer', function(data) {
    if (_elapsedTimer) clearInterval(_elapsedTimer);
    var el = document.getElementById(data.id);
    if (!el) return;
    var label = data.label || '';
    var startTime = Date.now();
    function tick() {
      var secs = Math.floor((Date.now() - startTime) / 1000);
      var m = Math.floor(secs / 60);
      var s = secs % 60;
      el.textContent = label + (m < 10 ? '0' : '') + m + ':' + (s < 10 ? '0' : '') + s;
    }
    tick();
    _elapsedTimer = setInterval(tick, 1000);
  });
  Shiny.addCustomMessageHandler('stopElapsedTimer', function(data) {
    if (_elapsedTimer) { clearInterval(_elapsedTimer); _elapsedTimer = null; }
  });

  /**
   * Build an indicator status table in the completion card.
   * data.containerId: target div ID
   * data.indicators: array of {name, status} objects
   * data.labels: {completed, failed, pending, indicator, status}
   */
  Shiny.addCustomMessageHandler('updateIndicatorsTable', function(data) {
    var container = document.getElementById(data.containerId);
    if (!container) return;
    var indicators = data.indicators || [];
    if (indicators.length === 0) { container.innerHTML = ''; return; }
    var labels = data.labels || {};
    var statusCell = function(s) {
      if (s === 'completed') return '<span class="text-success" style="font-size:1.1rem;">&#10003;</span>';
      return '<span class="text-danger" style="font-size:1.1rem;">&#10007;</span>';
    };
    var esc = function(x) {
      return String(x == null ? '' : x).replace(/[&<>"']/g, function(c) {
        return {'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'}[c];
      });
    };
    var html = '<table class="table table-sm table-striped mb-0" style="font-size:0.85rem;">';
    html += '<thead><tr><th>' + esc(labels.indicator || '') + '</th>';
    html += '<th class="text-center" style="width:60px;"></th></tr></thead><tbody>';
    for (var i = 0; i < indicators.length; i++) {
      var ind = indicators[i];
      html += '<tr><td>' + esc(ind.name) + '</td>';
      html += '<td class="text-center">' + statusCell(ind.status) + '</td></tr>';
    }
    html += '</tbody></table>';
    container.innerHTML = html;
  });

  Shiny.addCustomMessageHandler('updateText', function(data) {
    const id = data.id;
    const text = data.text;

    const el = document.getElementById(id);
    if (el) {
      el.textContent = text;
    }
  });

  /**
   * Handle HTML updates for specific elements
   */
  Shiny.addCustomMessageHandler('updateHTML', function(data) {
    const id = data.id;
    const html = data.html;

    const el = document.getElementById(id);
    if (el) {
      el.innerHTML = html;
    }
  });

  /**
   * Show/hide element by ID
   */
  Shiny.addCustomMessageHandler('showElement', function(data) {
    const id = data.id;
    const el = document.getElementById(id);
    if (el) {
      el.style.display = 'block';
      el.classList.remove('d-none');
    }
  });

  /**
   * Hide element by ID
   */
  Shiny.addCustomMessageHandler('hideElement', function(data) {
    const id = data.id;
    const el = document.getElementById(id);
    if (el) {
      el.style.display = 'none';
      el.classList.add('d-none');
    }
  });

  /**
   * Toggle computation mode on body (suppresses busy indicator flicker)
   */
  Shiny.addCustomMessageHandler('setComputingMode', function(data) {
    if (data.active) {
      document.body.classList.add('nemeton-computing');
    } else {
      document.body.classList.remove('nemeton-computing');
    }
  });

  /**
   * Collapse a Bootstrap collapse element by ID
   */
  Shiny.addCustomMessageHandler('collapseElement', function(data) {
    var el = document.getElementById(data.id);
    if (el && typeof bootstrap !== 'undefined') {
      var bsCollapse = bootstrap.Collapse.getOrCreateInstance(el, {toggle: false});
      bsCollapse.hide();
    }
  });

  /**
   * In-map loading overlay: semi-transparent white + spinner over the map.
   * The map stays visible beneath the overlay at all times — no full-page
   * cover, no body class, no opacity changes on the leaflet container.
   */
  window._mapLoadingTimer = null;
  Shiny.addCustomMessageHandler('showMapLoading', function(data) {
    var loadingId = data.loadingId;
    var show = data.show;
    var overlay = document.getElementById(loadingId);

    if (show) {
      // Cancel any pending hide timer
      if (window._mapLoadingTimer) {
        clearTimeout(window._mapLoadingTimer);
        window._mapLoadingTimer = null;
      }
      if (overlay) {
        overlay.classList.remove('d-none');
        overlay.style.display = 'flex';
      }
    } else {
      // Brief delay so the spinner is visible for at least a moment
      window._mapLoadingTimer = setTimeout(function() {
        window._mapLoadingTimer = null;
        if (overlay) {
          overlay.classList.add('d-none');
          overlay.style.display = 'none';
        }
      }, 300);
    }
  });


  // Mission 302 : Shiny supprime #shiny-notification-panel quand la derniere
  // notification disparait et le recree dans <body> a la suivante. On replace
  // tout nouveau panneau dans la pile unique des messages.
  function nemetonRangerPanneau() {
    var pile = document.getElementById('nemeton-pile-messages');
    var panneau = document.getElementById('shiny-notification-panel');
    if (pile && panneau && panneau.parentNode !== pile) pile.appendChild(panneau);
  }
  function nemetonObserverPanneau() {
    new MutationObserver(nemetonRangerPanneau)
      .observe(document.body, { childList: true });
    nemetonRangerPanneau();
  }
  if (document.body) nemetonObserverPanneau();
  else document.addEventListener('DOMContentLoaded', nemetonObserverPanneau);

  // ============================================================
  // Task Toast (fixed position, no DOM churn)
  // ============================================================

  /**
   * Update fixed task toast without creating/destroying DOM elements
   */
  Shiny.addCustomMessageHandler('updateTaskToast', function(data) {
    var wrapper = document.getElementById(data.wrapperId);
    var inner = document.getElementById(data.innerId);
    var textEl = document.getElementById(data.textId);
    var iconEl = document.getElementById(data.iconId);

    if (!wrapper || !textEl) return;

    // Mission 302 : le toast rejoint la pile unique des messages (bas droite)
    // pour ne jamais recouvrir le panneau de notifications Shiny.
    var pile = document.getElementById('nemeton-pile-messages');
    if (pile && wrapper.parentNode !== pile) pile.appendChild(wrapper);

    if (data.visible) {
      textEl.textContent = data.text || '';
      // Set toast style based on type
      if (inner) {
        var bg = data.type === 'warning' ? 'warning'
               : data.type === 'error' ? 'danger'
               : data.type === 'initializing' ? 'secondary'
               : 'info';
        inner.className = 'toast show align-items-center border-0 text-bg-' + bg;
      }
      if (iconEl) {
        var icon = data.type === 'warning' ? '\u26a0'
                 : data.type === 'error' ? '\u2716'
                 : data.type === 'initializing' ? '\u2699'
                 : '\u2139';
        iconEl.textContent = icon;
        // Rotate the gear icon while initializing, stop otherwise.
        if (data.type === 'initializing') {
          iconEl.classList.add('nmt-spin');
        } else {
          iconEl.classList.remove('nmt-spin');
        }
      }
      wrapper.style.display = 'block';

      // Auto-hide after duration (0 = keep visible until replaced).
      if (wrapper._hideTimer) clearTimeout(wrapper._hideTimer);
      if (data.duration && data.duration > 0) {
        wrapper._hideTimer = setTimeout(function() {
          wrapper.style.display = 'none';
        }, data.duration);
      }
    } else {
      wrapper.style.display = 'none';
      if (wrapper._hideTimer) clearTimeout(wrapper._hideTimer);
    }
  });

  // ============================================================
  // Download Toast (client-side, no Shiny roundtrip)
  //
  // shiny::downloadButton uses a synchronous href fetch — there is
  // no observable click event server-side, so the only way to give
  // the user a "working..." feedback during a large GeoPackage / PDF
  // export is to flash a notification straight from the button's
  // onclick. We use Shiny.notifications because the styling matches
  // the rest of the app (same toast slot as showNotification()).
  //
  // The toast auto-dismisses after 8 s; for very large exports the
  // browser's own download dialog appears well before that and the
  // user dismisses naturally. Idempotent: re-clicks reset the timer.
  // ============================================================
  window.nemetonShowDownloadToast = function(message) {
    if (!window.Shiny || !Shiny.notifications) return;
    var id = 'nemeton-download-toast';
    var html = '<i class="fa fa-gear fa-spin me-2" aria-hidden="true"></i>' +
               (message || 'Export en cours…');
    Shiny.notifications.show({
      id: id,
      html: html,
      type: 'default',
      // No auto-dismiss: the server-side hideDownloadToast handler
      // (sent at the end of the downloadHandler content function)
      // removes the toast exactly when the file is ready. The
      // 8 s auto-dismiss we used to have was too short for Quarto
      // + xelatex exports (typically 15-30 s) and the spinner
      // vanished before the browser's save dialog appeared.
      duration: null,
      closeButton: false
    });
    if (window._nemetonDownloadToastTimer) {
      clearTimeout(window._nemetonDownloadToastTimer);
    }
    // Safety net: even if the server-side hide message is lost or
    // the export crashes between the click and the file response,
    // the toast disappears on its own after 2 min.
    window._nemetonDownloadToastTimer = setTimeout(function() {
      Shiny.notifications.remove(id);
      window._nemetonDownloadToastTimer = null;
    }, 120000);
  };

  // Server-side dismiss: called by downloadHandler::content right
  // before returning, so the spinner disappears synchronously with
  // (or just before) the browser's save dialog.
  if (window.Shiny && Shiny.addCustomMessageHandler) {
    Shiny.addCustomMessageHandler('nemetonHideDownloadToast', function(message) {
      if (!Shiny.notifications) return;
      Shiny.notifications.remove('nemeton-download-toast');
      if (window._nemetonDownloadToastTimer) {
        clearTimeout(window._nemetonDownloadToastTimer);
        window._nemetonDownloadToastTimer = null;
      }
    });
  }


  // Enable / disable an element from the server, for real. A downloadButton is
  // an <a>: Shiny enables it as soon as its handler binds, so a plain
  // `disabled` attribute set in the UI does not keep it unclickable. The
  // server sends {id, disabled}; the class `disabled` (pointer-events: none in
  // Bootstrap) and aria-disabled follow.
  if (window.Shiny && Shiny.addCustomMessageHandler) {
    Shiny.addCustomMessageHandler('nemetonSetDisabled', function(data) {
      var el = document.getElementById(data.id);
      if (!el) return;
      var off = !!data.disabled;
      el.classList.toggle('disabled', off);
      el.setAttribute('aria-disabled', off ? 'true' : 'false');
      if (off) { el.setAttribute('disabled', 'disabled'); el.setAttribute('tabindex', '-1'); }
      else { el.removeAttribute('disabled'); el.removeAttribute('tabindex'); }
    });
  }


  // Per-session language: reload the page with ?lang= (other parameters kept),
  // instead of a process-wide option shared by every user.
  if (window.Shiny && Shiny.addCustomMessageHandler) {
    Shiny.addCustomMessageHandler('nemetonSetLang', function(data) {
      var url = new URL(window.location.href);
      url.searchParams.set('lang', data.lang);
      window.location.replace(url.toString());
    });
  }


  // ============================================================
  // Tour Persistence (localStorage)
  // ============================================================

  /**
   * Check if guided tour was already seen and inform Shiny
   */
  function initTourPersistence() {
    var tourSeen = localStorage.getItem('nemeton_tour_seen') === 'true';
    // Send to Shiny once connected (namespaced for home module)
    $(document).on('shiny:connected', function() {
      Shiny.setInputValue('home-tour_seen_browser', tourSeen, {priority: 'event'});
    });
  }

  /**
   * Mark tour as seen in localStorage
   */
  Shiny.addCustomMessageHandler('markTourSeen', function(data) {
    localStorage.setItem('nemeton_tour_seen', 'true');
  });

  /**
   * Reset tour flag (for manual restart)
   */
  Shiny.addCustomMessageHandler('resetTourSeen', function(data) {
    localStorage.removeItem('nemeton_tour_seen');
  });

  // ============================================================
  // Busy Indicator Suppression (JavaScript layer)
  //
  // bslib 0.6+ dynamically injects CSS/attributes to show a
  // white pulse overlay during Shiny busy state. CSS !important
  // rules alone cannot reliably override dynamically injected
  // styles. This JS layer actively removes the triggering
  // attributes and forces inline styles to prevent any overlay.
  // ============================================================

  function initBusyVisibility() {
    // === Layer 1: Block setAttribute('data-shiny-busy', ...) ===
    // Older Shiny/bslib versions set the attribute via setAttribute.
    var origSetAttribute = Element.prototype.setAttribute;
    Element.prototype.setAttribute = function(name, value) {
      if (name === 'data-shiny-busy') return;
      return origSetAttribute.call(this, name, value);
    };

    // === Layer 2: Block dataset.shinyBusy on <html> ===
    // bslib 0.6+ uses document.documentElement.dataset.shinyBusy = 'busy'
    // which bypasses setAttribute. Intercept at the property level.
    try {
      Object.defineProperty(document.documentElement.dataset, 'shinyBusy', {
        set: function() { /* block */ },
        get: function() { return undefined; },
        configurable: true
      });
    } catch (e) { /* fallback below */ }

    // === Layer 3: MutationObserver fallback ===
    // If the attribute or class gets set by any other means, remove it immediately.
    var htmlEl = document.documentElement;
    new MutationObserver(function(mutations) {
      if (htmlEl.hasAttribute('data-shiny-busy')) {
        htmlEl.removeAttribute('data-shiny-busy');
      }
      // Shiny 1.12+ adds .shiny-busy class to <html>
      if (htmlEl.classList.contains('shiny-busy')) {
        htmlEl.classList.remove('shiny-busy');
      }
    }).observe(htmlEl, { attributes: true, attributeFilter: ['data-shiny-busy', 'class'] });

    // === Layer 4: Force visibility on recalculating outputs ===
    // Shiny adds .recalculating class (opacity: 0.3) on outputs being
    // re-rendered. Override on both shiny:busy and shiny:outputinvalidated
    // to catch all timing scenarios.
    function forceRecalcVisible() {
      var recalc = document.querySelectorAll('.recalculating');
      for (var j = 0; j < recalc.length; j++) {
        recalc[j].style.setProperty('opacity', '1', 'important');
        recalc[j].style.setProperty('visibility', 'visible', 'important');
      }
      // Also force children of recalculating widgets to stay visible
      var widgetChildren = document.querySelectorAll('.recalculating > *');
      for (var k = 0; k < widgetChildren.length; k++) {
        widgetChildren[k].style.setProperty('opacity', '1', 'important');
        widgetChildren[k].style.setProperty('visibility', 'visible', 'important');
      }
    }
    $(document).on('shiny:busy shiny:outputinvalidated shiny:recalculating', forceRecalcVisible);
  }


  // ============================================================
  // Initialization
  // ============================================================

  /**
   * Initialize all custom functionality
   */
  function init() {
    initKeyboardNavigation();
    initFocusTrap();
    initTouchSupport();
    initFormValidation();
    initLiveRegion();
    initTourPersistence();
    initBusyVisibility();
  }

  // Run on DOM ready
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', init);
  } else {
    init();
  }

  // Re-initialize after Shiny updates
  $(document).on('shiny:value', function() {
    initFormValidation();
    // Re-initialize bslib tooltips after dynamic content updates
    initBslibTooltips();
  });


  // ============================================================
  // bslib Tooltip Reinitialization
  // ============================================================

  /**
   * Force bslib web components to reconnect after dynamic rendering.
   * bslib tooltips use custom elements that may not auto-initialize
   * when inserted via Shiny renderUI.
   */
  function initBslibTooltips() {
    // Find all bslib-tooltip elements
    var tooltips = document.querySelectorAll('bslib-tooltip');
    tooltips.forEach(function(tooltip) {
      // Force reconnection by briefly removing and re-adding to DOM
      if (!tooltip._initialized) {
        var parent = tooltip.parentNode;
        var next = tooltip.nextSibling;
        parent.removeChild(tooltip);
        if (next) {
          parent.insertBefore(tooltip, next);
        } else {
          parent.appendChild(tooltip);
        }
        tooltip._initialized = true;
      }
    });
  }


  /**
   * htmlwidgets inside a modal. DT and leaflet postpone their rendering while
   * their container has no size (DT `lazyRender`), which is the case during
   * the modal's opening animation. htmlwidgets resumes them on
   * `shown.htmlwidgets` / `shown.bs.tab` / `shown.bs.collapse`, but not on
   * `shown.bs.modal`: without this relay the Marculus detail dialog showed an
   * empty map and no table (Chrome headless, v0.150.0.9001).
   */
  $(document).on('shown.bs.modal', function(e) {
    $(e.target).trigger('shown.htmlwidgets');
  });

  /**
   * Server-driven click on an element by id. Lets an async task end by
   * triggering a hidden `downloadButton` (a downloadHandler cannot wait for
   * an ExtendedTask by itself). The hidden output must be declared
   * `suspendWhenHidden = FALSE`, or Shiny never gives the link its href.
   */
  Shiny.addCustomMessageHandler('nemetonClickElement', function(data) {
    var el = document.getElementById(data.id);
    if (el) el.click();
  });

  /**
   * Server-driven enable/disable of a button by id, WITHOUT rewriting its
   * content. updateActionButton() blanks an input_task_button's label (icon +
   * text + busy states live in inner spans it overwrites); toggling `disabled`
   * on the <button> greys it out while preserving the label.
   */
  Shiny.addCustomMessageHandler('nemetonSetDisabled', function(data) {
    var el = document.getElementById(data.id);
    if (!el) return;
    var btn = (el.tagName === 'BUTTON') ? el : (el.querySelector('button') || el);
    btn.disabled = !!data.disabled;
    btn.classList.toggle('disabled', !!data.disabled);
    btn.setAttribute('aria-disabled', data.disabled ? 'true' : 'false');
  });

})();
