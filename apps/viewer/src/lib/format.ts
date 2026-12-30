import type { Screen, Trigger } from "@/lib/manifest-schema";

const dateFormat = new Intl.DateTimeFormat(undefined, { dateStyle: "medium", timeStyle: "short" });

export const formatDate = (iso: string): string => {
  const date = new Date(iso);

  return Number.isNaN(date.getTime()) ? iso : dateFormat.format(date);
};

export const formatDuration = (ms: number): string => {
  if (ms < 1000) return `${Math.round(ms)} ms`;
  const seconds = ms / 1000;

  if (seconds < 60) return `${seconds.toFixed(1)} s`;
  const minutes = Math.floor(seconds / 60);

  return `${minutes} min ${Math.round(seconds % 60)} s`;
};

export const pluralize = (count: number, singular: string): string =>
  `${count.toLocaleString()} ${singular}${count === 1 ? "" : "s"}`;

export const triggerLabel = (trigger: Trigger): string => `${trigger.role} “${trigger.name}”`;

export const screenTitle = (screen: Screen): string =>
  screen.title.trim() === "" ? "Untitled screen" : screen.title;
