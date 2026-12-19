if (navigator.clipboard) {
  for (const button of document.querySelectorAll('[data-copy]')) {
    const code = document.getElementById(button.dataset.copy);
    button.hidden = false;
    button.setAttribute('aria-label', 'Copy ' + button.previousElementSibling.textContent);
    let timer;
    button.addEventListener('click', async () => {
      clearTimeout(timer);
      try {
        await navigator.clipboard.writeText(code.textContent);
        button.textContent = 'Copied';
      } catch {
        window.getSelection().selectAllChildren(code);
        button.textContent = 'Text selected';
      }
      timer = setTimeout(() => { button.textContent = 'Copy'; }, 1800);
    });
  }
}
