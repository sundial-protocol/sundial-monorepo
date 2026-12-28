import { once } from "node:events";
import { readFileSync } from "node:fs";
import { createServer } from "node:http";
import type { AddressInfo } from "node:net";
import { describe, expect, it } from "vitest";

// Loading undici replaces the dispatcher behind Node's built-in fetch. undici 8
// does this in a way that breaks Node 22 and 23: a POST that sets its own
// content-length fails with "invalid content-length header". Lucid's Kupmios
// provider sends such POSTs to Ogmios, so the node could not reach L1.
import "@effect/platform-node/Undici";

const read = (path: string) =>
  readFileSync(new URL(path, import.meta.url), "utf8");

const major = (text: string, pattern: RegExp) =>
  Number(pattern.exec(text)?.[1]);

const supportedMajor = major(
  JSON.parse(read("../../package.json")).engines.node,
  /^>=(\d+)$/,
);
const runningMajor = major(process.versions.node, /^(\d+)\./);

describe("Node.js runtime", () => {
  it("uses the same supported Node.js major in the Docker image and CI", () => {
    const docker = major(read("../../Dockerfile"), /^FROM node:(\d+)/m);
    const ci = major(
      read("../../../../.github/actions/setup-l2/action.yml"),
      /node-version: (\d+)/,
    );

    expect(docker).toBeGreaterThanOrEqual(supportedMajor);
    expect(ci).toBe(docker);
  });

  // Skipped on unsupported versions, where it is known to fail.
  it.skipIf(runningMajor < supportedMajor)(
    "sends a fetch POST with content-length after undici is loaded",
    async () => {
      const server = createServer((req, res) => {
        req.pipe(res);
      });
      server.listen(0, "127.0.0.1");
      await once(server, "listening");

      try {
        const { port } = server.address() as AddressInfo;
        const body = JSON.stringify({ jsonrpc: "2.0" });
        const response = await fetch(`http://127.0.0.1:${port}`, {
          method: "POST",
          headers: { "Content-Length": Buffer.byteLength(body).toString() },
          body,
        });

        expect(await response.text()).toBe(body);
      } finally {
        server.closeAllConnections();
        server.close();
      }
    },
  );
});
