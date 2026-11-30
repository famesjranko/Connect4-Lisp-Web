// The inline script in index.html reads the same key before the first paint.
const STORAGE_KEY = "connect4-color-mode";

type ColorMode = "light" | "dark";

function isColorMode(value: unknown): value is ColorMode {
  return value === "light" || value === "dark";
}

function storedMode(): ColorMode | null {
  try {
    const value = localStorage.getItem(STORAGE_KEY);
    return isColorMode(value) ? value : null;
  } catch {
    // Storage can be blocked. The mode then follows the system for this visit.
    return null;
  }
}

/** Binds the Light and Dark buttons. Without a saved choice the page follows the system setting. */
export function bindColorMode(toggle: HTMLElement): void {
  const root = document.documentElement;
  const buttons = [...toggle.querySelectorAll<HTMLButtonElement>("button[data-mode]")];
  const systemLight = matchMedia("(prefers-color-scheme: light)");
  // A click counts as a choice even when storage is blocked.
  let chosen = storedMode() !== null;

  const apply = (mode: ColorMode) => {
    root.dataset.mode = mode;
    for (const button of buttons) button.setAttribute("aria-pressed", String(button.dataset.mode === mode));
  };

  for (const button of buttons) {
    button.addEventListener("click", () => {
      const mode = button.dataset.mode;
      if (!isColorMode(mode)) return;
      apply(mode);
      chosen = true;
      try {
        localStorage.setItem(STORAGE_KEY, mode);
      } catch {
        // The choice still applies to this visit.
      }
    });
  }
  systemLight.addEventListener("change", () => {
    if (!chosen) apply(systemLight.matches ? "light" : "dark");
  });
  apply(isColorMode(root.dataset.mode) ? root.dataset.mode : systemLight.matches ? "light" : "dark");
}
