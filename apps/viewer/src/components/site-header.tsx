import { Link } from "@tanstack/react-router";

export const SiteHeader = () => (
  <header className="border-b bg-background/85 backdrop-blur supports-backdrop-filter:bg-background/70">
    <div className="mx-auto flex h-12 w-full max-w-7xl items-center justify-between px-4 sm:px-6">
      <Link
        to="/"
        className="-mx-1.5 flex items-center gap-2 rounded-md px-1.5 py-1 text-sm font-semibold tracking-tight outline-none focus-visible:ring-3 focus-visible:ring-ring/50"
      >
        <img src="/favicon.svg" alt="" className="size-5" />
        Flowshot
      </Link>
      <nav aria-label="Primary" className="flex items-center gap-4 text-sm">
        <Link
          to="/"
          className="text-muted-foreground transition-colors hover:text-foreground [&.active]:font-medium [&.active]:text-foreground"
        >
          Screens
        </Link>
        <Link
          to="/code"
          className="text-muted-foreground transition-colors hover:text-foreground [&.active]:font-medium [&.active]:text-foreground"
        >
          Code
        </Link>
      </nav>
    </div>
  </header>
);
