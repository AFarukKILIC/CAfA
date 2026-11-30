(function () {
  'use strict';
  const themes = ['classic', 'academic', 'dark'];
  const cookieName = 'cafa-theme=';
  const root = document.documentElement;
  // Cookies span loopback ports, including a new port on each desktop launch.
  const cookiePath = location.pathname.slice(0, location.pathname.lastIndexOf('/') + 1);
  const stored = document.cookie.split('; ').find(cookie => cookie.startsWith(cookieName));
  const initial = stored?.slice(cookieName.length);
  root.dataset.cafaTheme = themes.includes(initial) ? initial : 'classic';

  document.addEventListener('DOMContentLoaded', () => {
    const picker = document.getElementById('cafa-theme');
    picker.value = root.dataset.cafaTheme;
    picker.addEventListener('change', () => {
      if (!themes.includes(picker.value)) return;
      root.dataset.cafaTheme = picker.value;
      const secure = location.protocol === 'https:' ? '; Secure' : '';
      document.cookie = `${cookieName}${picker.value}; Path=${cookiePath}; Max-Age=31536000; SameSite=Lax${secure}`;
    });
  });
})();
