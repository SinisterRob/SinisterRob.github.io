const theme = document.querySelector("#theme");
const label = () => {
  theme.textContent = document.documentElement.dataset.theme === "dark" ? "Light" : "Dark";
};
theme.hidden = false;
label();
theme.addEventListener("click", () => {
  const next = document.documentElement.dataset.theme === "dark" ? "light" : "dark";
  document.documentElement.dataset.theme = next;
  label();
  try { localStorage.setItem("rj-theme", next); } catch {}
});
const copyButton = document.querySelector("#copy");
if (copyButton && navigator.clipboard) {
  copyButton.hidden = false;
  copyButton.addEventListener("click", async () => {
    try {
      await navigator.clipboard.writeText(document.querySelector("#snippet").textContent);
      copyButton.textContent = "Copied";
      setTimeout(() => { copyButton.textContent = "Copy code"; }, 1800);
    } catch {
      copyButton.textContent = "Select text to copy";
    }
  });
}
