/* Four-step first-run tour. Does not touch analysis state. */
(function () {
  'use strict';
  const STEPS = {
    tr: [
      { title: "CAfA'ya hoş geldiniz", body: "1/5 · Önce verinizi yükleyin (veya örnek veriyle başlayın). Ayırıcı/ondalık değişince İçe aktarmayı uygula demeyi unutmayın." },
      { title: "Doğru motoru seçin", body: "2/5 · Toplam puan kullanıyorsanız Gözlenen yol analizi; madde göstergeleriniz varsa Gizil SEM. Yanlış seçim en sık hatadır." },
      { title: "Tuvalde modeli çizin", body: "3/5 · Bağımsız (X), aracı (M) ve bağımlı (Y) ekleyin; Yol çiz ile okları oluşturun. Analizin kaynağı her zaman tuvaldir." },
      { title: "Düzenleyici (W) ekleyebilirsiniz", body: "4/5 · Bir yolun gücünün üçüncü bir değişkene bağlı olup olmadığını görmek için Düzenleyici (W) ekleyin; ardından W ⇢ Yolu düzenle ile W'yi ilgili oka bağlayın. Böylece düzenleyicilik / koşullu aracılık da incelenir." },
      { title: "Özeti okuyup çalıştırın", body: "5/5 · Model kontrolündeki özeti okuyun, sonra Analizi çalıştırın. Sonuçlarda önce ÖZET BULGULAR bölümüne bakın; W varsa koşullu etkiler ve indeks de gelir." }
    ],
    en: [
      { title: "Welcome to CAfA", body: "1/5 · Load your data first (or start with an example). After changing delimiter/decimal, press Apply re-import." },
      { title: "Pick the right engine", body: "2/5 · Use Observed path analysis for total scores; Latent SEM only with item indicators. Wrong choice is the most common mistake." },
      { title: "Draw the model", body: "3/5 · Add Independent (X), Mediator (M) and Dependent (Y); use Draw path for arrows. The canvas is always the analysis source." },
      { title: "You can add a Moderator (W)", body: "4/5 · To see whether a path depends on a third variable, add Moderator (W), then use W ⇢ Moderate path to link W to that arrow. This enables moderation / conditional mediation." },
      { title: "Read the plan, then run", body: "5/5 · Read the plan in Model check, then Run analysis. Start with SUMMARY FINDINGS; if W is present you also get conditional effects and the index." }
    ]
  };
  let step = 0, language = 'tr';
  function $(id) { return document.getElementById(id); }
  function lang() {
    const active = document.querySelector('[data-page-language].active');
    return active && active.dataset.pageLanguage === 'en' ? 'en' : language;
  }
  function render() {
    const tour = $('cafa-tour');
    if (!tour || tour.hidden) return;
    const pack = STEPS[lang()] || STEPS.tr;
    const cur = pack[Math.min(step, pack.length - 1)];
    $('tour-title').textContent = cur.title;
    $('tour-body').textContent = cur.body;
    tour.querySelectorAll('.tour-dot').forEach((d, i) => d.classList.toggle('active', i === step));
    $('tour-next').textContent = step >= pack.length - 1 ? (lang() === 'en' ? 'Start' : 'Başla') : (lang() === 'en' ? 'Next' : 'Devam');
  }
  function open() {
    step = 0;
    const tour = $('cafa-tour');
    if (!tour) return;
    tour.hidden = false;
    render();
    $('tour-next')?.focus();
  }
  function close() {
    const tour = $('cafa-tour');
    if (!tour) return;
    tour.hidden = true;
    try { localStorage.setItem('cafa-tour-seen', '1'); } catch (e) {}
  }
  function next() {
    const pack = STEPS[lang()] || STEPS.tr;
    if (step >= pack.length - 1) close();
    else { step += 1; render(); }
  }
  function init() {
    const tour = $('cafa-tour');
    if (!tour) return;
    $('tour-skip')?.addEventListener('click', close);
    $('tour-next')?.addEventListener('click', next);
    $('tour-restart')?.addEventListener('click', open);
    document.querySelectorAll('[data-choose-language]').forEach(b => b.addEventListener('click', () => {
      language = b.dataset.chooseLanguage === 'en' ? 'en' : 'tr';
      let seen = false;
      try { seen = localStorage.getItem('cafa-tour-seen') === '1'; } catch (e) {}
      if (!seen) setTimeout(open, 250);
      else render();
    }));
    document.querySelectorAll('[data-page-language]').forEach(b => b.addEventListener('click', () => {
      language = b.dataset.pageLanguage === 'en' ? 'en' : 'tr';
      render();
    }));
  }
  document.addEventListener('DOMContentLoaded', init);
})();
