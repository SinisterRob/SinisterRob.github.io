// The head script sets the saved or system theme before first paint.
const themeButton = document.getElementById('theme-toggle');
function applyTheme(theme) {
  const dark = theme === 'dark';
  document.documentElement.dataset.theme = theme;
  themeButton.setAttribute('aria-pressed', String(dark));
  themeButton.title = dark ? 'Switch to light theme' : 'Switch to dark theme';
  themeButton.setAttribute('aria-label', themeButton.title);
  document.querySelector('meta[name="theme-color"]').content = dark ? '#0e1013' : '#f7f4ee';
}
applyTheme(document.documentElement.dataset.theme);
themeButton.addEventListener('click', () => {
  const next = document.documentElement.dataset.theme === 'dark' ? 'light' : 'dark';
  applyTheme(next);
  try { localStorage.setItem('rj-theme', next); } catch {}
});
