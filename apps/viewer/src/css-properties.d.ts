import "react";

declare module "react" {
  interface CSSProperties {
    /** CSS custom properties, such as the `--gap` the toggle group sets. */
    [property: `--${string}`]: string | number | undefined;
  }
}
