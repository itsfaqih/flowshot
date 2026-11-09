import type { ViewTheme, ViewThemeInput } from "@diagram/view";

type CanvasColor = Exclude<keyof ViewTheme["colors"], "shadow">;

/** Every canvas colour in the viewer's own tokens, so the canvas follows index.css in light and dark. */
const colorTokens: Record<CanvasColor, string> = {
  background: "var(--muted)",
  card: "var(--card)",
  cardLine: "var(--border)",
  cardLineHover: "color-mix(in oklch, var(--foreground) 25%, transparent)",
  ink: "var(--card-foreground)",
  muted: "var(--muted-foreground)",
  edge: "color-mix(in oklch, var(--foreground) 25%, transparent)",
  badgeFill: "var(--secondary)",
  badgeInk: "var(--secondary-foreground)",
  well: "var(--muted)",
  focus: "var(--ring)",
  focusRing: "color-mix(in oklch, var(--ring) 50%, transparent)",
  match: "var(--ring)",
  matchRing: "color-mix(in oklch, var(--ring) 50%, transparent)",
};

const hexChannel = (value: number): string => value.toString(16).padStart(2, "0");

/**
 * Reads the tokens as the page now resolves them and returns the canvas theme.
 * The canvas takes only #rrggbbaa, so each colour is painted on a 1px canvas and read back.
 */
export const resolveCanvasTheme = (): ViewThemeInput => {
  const probe = document.createElement("span");
  probe.style.display = "none";
  document.body.append(probe);
  const pixel = document.createElement("canvas").getContext("2d", { willReadFrequently: true });

  const hex = (css: string): `#${string}` => {
    probe.style.color = css;

    if (pixel === null) return "#00000000";
    pixel.clearRect(0, 0, 1, 1);
    pixel.fillStyle = "transparent";
    pixel.fillStyle = getComputedStyle(probe).color;
    pixel.fillRect(0, 0, 1, 1);

    return `#${Array.from(pixel.getImageData(0, 0, 1, 1).data, hexChannel).join("")}`;
  };

  const font = (className: string): string => {
    probe.className = className;

    return getComputedStyle(probe).fontFamily;
  };

  const theme: ViewThemeInput = {
    colors: Object.fromEntries(Object.entries(colorTokens).map(([key, css]) => [key, hex(css)])),
    fonts: { sans: font("font-sans"), mono: font("font-mono") },
  };

  probe.remove();

  return theme;
};
