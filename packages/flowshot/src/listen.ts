import type { Server } from "node:http";
import { z } from "zod";

const TcpAddress = z.object({ address: z.string(), port: z.number().int() });

/** Listens on `port` (0 for a free one) and returns the server's base URL. */
export const listen = async (server: Server, port: number, host: string): Promise<string> => {
  await new Promise<void>((done) => server.listen(port, host, done));
  const { address, port: bound } = TcpAddress.parse(server.address());
  const shownHost = address.includes(":") ? `[${address}]` : address;

  return `http://${shownHost}:${bound}/`;
};

export const closeServer = (server: Server): Promise<void> =>
  new Promise((done, fail) => server.close((error) => (error ? fail(error) : done())));
