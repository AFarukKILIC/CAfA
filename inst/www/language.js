/* Per-window language selection. Input values, user data and analysis state stay intact. */
(function () {
  'use strict';
  let dictionary = {}, language = 'tr', ready = false, scheduled = false;
  const textRecords = new WeakMap(), attributeRecords = new WeakMap();
  function translate(source) {
    if (language !== 'en') return source;
    const trimmed = source.trim();
    if (dictionary[trimmed]) return source.replace(trimmed, dictionary[trimmed]);
    return source
      .replace(/(\d+) değişken · (\d+) yol · (\d+) etkileşim/g, '$1 variables · $2 paths · $3 interactions')
      .replace(/(\d+) tam gözlem · (\d+) satır eksik nedeniyle dışarıda/g, '$1 complete observations · $2 rows omitted due to missing values')
      .replace(/güven ·/g, 'confidence ·')
      .replace(/Desteklenen modeller:/g, 'Supported models:')
      .replace(/Kovaryatlar:/g, 'Covariates:')
      .replace(/Düzenleyici bağlantısı:/g, 'Moderator link:');
  }
  function excluded(el) {
    return !el || el.closest('script,style,textarea,pre,code,td,.variable-chip,.selectize-input .item,[data-page-language],#language-gate') ||
      (el.closest('svg') && !el.classList.contains('role-label')) ||
      el.closest('#x,#y,#m,#w,#cov,#equation,#moderated_path,.path-list');
  }
  function apply() {
    scheduled = false;
    if (!ready) return;
    const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
    let node;
    while ((node = walker.nextNode())) {
      if (excluded(node.parentElement)) continue;
      let record = textRecords.get(node);
      if (!record || node.data !== record.shown) record = {source:node.data};
      record.shown = translate(record.source);
      if (node.data !== record.shown) node.data = record.shown;
      textRecords.set(node, record);
    }
    document.querySelectorAll('[placeholder],[title],[aria-label]').forEach(el => {
      if (excluded(el) || el.id === 'measurement') return;
      const records = attributeRecords.get(el) || {};
      ['placeholder','title','aria-label'].forEach(attr => {
        const current = el.getAttribute(attr);
        if (current === null) return;
        let record = records[attr];
        if (!record || current !== record.shown) record = {source:current};
        record.shown = translate(record.source);
        if (current !== record.shown) el.setAttribute(attr, record.shown);
        records[attr] = record;
      });
      attributeRecords.set(el, records);
    });
    document.documentElement.lang = language;
    document.querySelectorAll('[data-page-language]').forEach(b => {
      b.classList.toggle('active',b.dataset.pageLanguage === language);
      b.setAttribute('aria-pressed',String(b.dataset.pageLanguage === language));
    });
  }
  function schedule() {
    if (!scheduled) { scheduled = true; requestAnimationFrame(apply); }
  }
  function choose(next) {
    language = next === 'en' ? 'en' : 'tr';
    document.getElementById('language-gate').hidden = true;
    document.querySelector('.cafa-shell').inert = false;
    if (window.Shiny) Shiny.setInputValue('language',language,{priority:'event'});
    apply();
    document.querySelector('.cafa-nav button.active')?.focus();
  }
  async function init() {
    const gate = document.getElementById('language-gate');
    if (!gate) return;
    document.querySelector('.cafa-shell').inert = true;
    document.querySelectorAll('[data-choose-language],[data-page-language]').forEach(b => {
      b.onclick = () => choose(b.dataset.chooseLanguage || b.dataset.pageLanguage);
    });
    try {
      const response = await fetch('cafa-assets/translations.json?v=0.6-fixes');
      if (!response.ok) throw new Error('Could not load translations');
      dictionary = await response.json(); ready = true;
      document.querySelectorAll('[data-choose-language]').forEach(b => b.disabled = false);
    } catch (error) {
      document.getElementById('language-error').textContent = 'Dil dosyası yüklenemedi / Could not load translations. Reload the app.';
      ready = true;
      document.querySelectorAll('[data-choose-language]').forEach(b => b.disabled = false);
    }
    new MutationObserver(schedule).observe(document.body,{childList:true,subtree:true,characterData:true});
    document.querySelector('[data-choose-language]')?.focus();
    if (window.jQuery) window.jQuery(document).on('shiny:connected',() => {
      Shiny.setInputValue('language',language,{priority:'event'});
    });
  }
  document.addEventListener('DOMContentLoaded',init);
})();
