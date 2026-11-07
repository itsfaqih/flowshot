import { createRootRoute, Link, Outlet } from "@tanstack/react-router";
import { SiteHeader } from "@/components/site-header";
import { buttonVariants } from "@/components/ui/button";
import {
  Empty,
  EmptyContent,
  EmptyDescription,
  EmptyHeader,
  EmptyTitle,
} from "@/components/ui/empty";
import { ViewerSearch } from "@/lib/manifest";
import { cn } from "@/lib/utils";

const NotFound = () => (
  <main className="mx-auto w-full max-w-7xl px-4 py-16 sm:px-6">
    <Empty>
      <EmptyHeader>
        <EmptyTitle>
          <h1>Page not found</h1>
        </EmptyTitle>
        <EmptyDescription>This address is not part of the viewer.</EmptyDescription>
      </EmptyHeader>
      <EmptyContent>
        <Link to="/" className={cn(buttonVariants({ variant: "outline" }))}>
          Back to all screens
        </Link>
      </EmptyContent>
    </Empty>
  </main>
);

const RootLayout = () => (
  <div className="flex min-h-dvh flex-col">
    <SiteHeader />
    <Outlet />
  </div>
);

export const Route = createRootRoute({
  validateSearch: ViewerSearch,
  component: RootLayout,
  notFoundComponent: NotFound,
});
