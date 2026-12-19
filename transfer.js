(async () => {
  const byId = id => document.getElementById(id);
  const shift = byId("shift");
  const target = byId("target");
  const reset = byId("reset");
  const status = byId("status");
  try {
    const response = await fetch("/transfer.wasm");
    if (!response.ok) throw new Error("Missing module");
    const { instance } = await WebAssembly.instantiate(await response.arrayBuffer());
    const update = () => {
      const [mean, weight, sd] = [0, 1, 2].map(field =>
        instance.exports.estimate(shift.valueAsNumber, target.valueAsNumber, field)
      );
      byId("shift-value").value = shift.value;
      byId("target-value").value = target.value;
      byId("mean").textContent = mean.toFixed(2);
      byId("spread").textContent = "Posterior SD " + sd.toFixed(2);
      byId("historical").textContent = "Historical " + (100 * (1 - weight)).toFixed(1) + "%";
      byId("current").textContent = "New " + (100 * weight).toFixed(1) + "%";
      document.querySelector(".weights span").style.width = (100 * (1 - weight)) + "%";
    };
    update();
    for (const input of [shift, target]) {
      input.disabled = false;
      input.addEventListener("input", update);
    }
    reset.disabled = false;
    reset.addEventListener("click", () => {
      shift.value = shift.defaultValue;
      target.value = target.defaultValue;
      update();
    });
    status.textContent = "A larger shift SD puts more weight on the new estimate. A larger SD for the new estimate does the opposite.";
  } catch {
    status.textContent = "WebAssembly could not load. The default calculation and Rust example are available below.";
  }
})();
