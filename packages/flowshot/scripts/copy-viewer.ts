import { cp, rm, stat } from "node:fs/promises";
import { fileURLToPath } from "node:url";

const from = fileURLToPath(new URL("../../../apps/viewer/dist/", import.meta.url));
const to = fileURLToPath(new URL("../dist/viewer/", import.meta.url));

const built = await stat(from).then(
  (info) => info.isDirectory(),
  () => false,
);

if (!built)
  throw new Error(
    `No viewer build at ${from}. Run \`vp run --filter @flowshot/viewer build\` first.`,
  );

await rm(to, { recursive: true, force: true });

await cp(from, to, { recursive: true });

process.stdout.write(`Copied viewer assets to ${to}\n`);
