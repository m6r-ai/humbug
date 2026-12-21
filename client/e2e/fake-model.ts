import { createServer } from "node:http";
import type { ServerResponse } from "node:http";
import type { AddressInfo } from "node:net";

/**
 * A stand-in for a model server, speaking the OpenAI-compatible API Humbug's vLLM backend uses.
 *
 * Each reply is the next one given to `reply`, streamed a piece at a time,
 * so a test can watch a response arrive.  A reply the client stops is
 * abandoned at once.
 */
export interface FakeModel {
  /** The address Humbug's vLLM backend is configured with. */
  url: string;
  /** Set the next reply: its pieces and the time between them. */
  reply(pieces: string[], intervalMs: number): void;
  /** How many replies have been asked for. */
  requests(): number;
  close(): Promise<void>;
}

/** The model Humbug knows to be served by vLLM, which the fake serves. */
export const FAKE_MODEL = "gemma3:27b";

export async function startFakeModel(): Promise<FakeModel> {
  let next: { pieces: string[]; intervalMs: number } = { pieces: ["Hello."], intervalMs: 10 };
  let asked = 0;
  const open = new Set<ServerResponse>();
  const server = createServer((request, response) => {
    if (request.method === "GET" && request.url?.endsWith("/models")) {
      response.writeHead(200, { "Content-Type": "application/json" });
      response.end(JSON.stringify({ data: [{ id: FAKE_MODEL }] }));
      return;
    }

    request.resume();
    request.on("end", () => {
      asked += 1;
      const { pieces, intervalMs } = next;
      open.add(response);
      response.writeHead(200, { "Content-Type": "text/event-stream" });
      let index = 0;
      const send = (): void => {
        if (response.destroyed) {
          open.delete(response);
          return;
        }

        if (index < pieces.length) {
          const chunk = { choices: [{ index: 0, delta: { content: pieces[index] } }] };
          response.write(`data: ${JSON.stringify(chunk)}\n\n`);
          index += 1;
          setTimeout(send, intervalMs);
          return;
        }

        const usage = { prompt_tokens: 10, completion_tokens: pieces.length, total_tokens: 10 + pieces.length };
        response.write(`data: ${JSON.stringify({ choices: [{ index: 0, delta: {}, finish_reason: "stop" }], usage })}\n\n`);
        response.end("data: [DONE]\n\n");
        open.delete(response);
      };
      send();
    });
  });
  await new Promise<void>((listening) => server.listen(0, "127.0.0.1", listening));
  const { port } = server.address() as AddressInfo;
  return {
    url: `http://127.0.0.1:${port}/v1/chat/completions`,
    reply: (pieces, intervalMs) => {
      next = { pieces, intervalMs };
    },
    requests: () => asked,
    close: async () => {
      for (const response of open) {
        response.destroy();
      }

      await new Promise((closed) => server.close(closed));
    },
  };
}
