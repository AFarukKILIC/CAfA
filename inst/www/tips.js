/* Re-init Bootstrap / bslib tooltips after Shiny re-renders diag_table. */
(function () {
  'use strict';

  function initTooltips(root) {
    const scope = root || document;
    if (!window.bootstrap || !bootstrap.Tooltip) return;
    scope.querySelectorAll('.col-info[data-bs-toggle="tooltip"]').forEach(function (el) {
      const existing = bootstrap.Tooltip.getInstance(el);
      if (existing) existing.dispose();
      new bootstrap.Tooltip(el, {
        container: 'body',
        placement: el.getAttribute('data-bs-placement') || 'bottom',
        trigger: 'hover focus',
        customClass: el.getAttribute('data-bs-custom-class') || 'diag-bs-tooltip',
        title: el.getAttribute('data-bs-title') || el.getAttribute('title') || ''
      });
    });
  }

  function schedule(root) {
    setTimeout(function () { initTooltips(root); }, 0);
  }

  if (window.jQuery) {
    jQuery(document).on('shiny:value', function (event) {
      if (event.name === 'diag_table') schedule(document.getElementById('diag_table'));
    });
  }

  function dropzoneFileInput(zone) {
    return zone.querySelector('input[type="file"]');
  }

  function initDropzone() {
    const zone = document.getElementById('cafa-dropzone');
    if (!zone || zone.dataset.bound === '1') return;
    zone.dataset.bound = '1';
    zone.setAttribute('role', 'button');
    zone.setAttribute('tabindex', '0');
    zone.setAttribute('aria-label', 'Dosya yükle: sürükleyip bırakın veya tıklayarak seçin');

    const on = function () { zone.classList.add('is-dragover'); };
    const off = function () { zone.classList.remove('is-dragover'); };
    const openPicker = function () {
      const input = dropzoneFileInput(zone);
      if (!input || input.disabled) return;
      input.click();
    };

    zone.addEventListener('click', function (e) {
      // Let the native file control handle its own click when it is the target.
      if (e.target && e.target.closest && e.target.closest('input[type="file"]')) return;
      e.preventDefault();
      openPicker();
    });
    zone.addEventListener('keydown', function (e) {
      if (e.key === 'Enter' || e.key === ' ') {
        e.preventDefault();
        openPicker();
      }
    });

    ['dragenter', 'dragover'].forEach(function (ev) {
      zone.addEventListener(ev, function (e) {
        e.preventDefault();
        e.stopPropagation();
        on();
      });
    });
    ['dragleave', 'drop'].forEach(function (ev) {
      zone.addEventListener(ev, function () { off(); });
    });
  }

  document.addEventListener('DOMContentLoaded', function () {
    schedule(document);
    initDropzone();
  });
  if (window.Shiny) {
    document.addEventListener('shiny:connected', function () {
      schedule(document);
      initDropzone();
    });
  }
})();
