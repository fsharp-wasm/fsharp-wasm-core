// A server for `POST /sql` over the embedded SurrealDB engine of Node: the body is run as SurrealQL, and the answer has the shape of the real server's: an array with one
// `{ time, status, result | detail }` for each statement.  What it checks is the SurrealQL that FSharp.Wasm.Store sends, in a real engine; the HTTP of a real server (its headers and
// its refusals) is not here.   node shim.mjs [port]
import http from 'node:http';
import { Surreal } from 'surrealdb';
import { createNodeEngines } from '@surrealdb/node';

const db = new Surreal({ engines: createNodeEngines() });
await db.connect('mem://');
await db.use({ namespace: 'app', database: 'check' });
const port = Number(process.argv[2] ?? 8123);
const json = (v) => JSON.stringify(v, (_, x) => (typeof x === 'bigint' ? Number(x) : x));

http.createServer(async (req, res) => {
  if (req.method !== 'POST' || req.url !== '/sql') { res.writeHead(404); res.end('{"code":404,"description":"not found"}'); return; }
  let body = '';
  for await (const chunk of req) body += chunk;
  try {
    const responses = await db.query(body).responses();
    const out = responses.map((r) => (r.success ? { time: '1ms', status: 'OK', result: r.result } : { time: '1ms', status: 'ERR', detail: r.error?.message ?? String(r.error) }));
    res.writeHead(200, { 'content-type': 'application/json' });
    res.end(json(out));
  } catch (e) {
    res.writeHead(400, { 'content-type': 'application/json' });
    res.end(json({ code: 400, details: 'Request problems detected', description: String(e?.message ?? e), information: String(e?.message ?? e) }));
  }
}).listen(port, '127.0.0.1', () => console.log(`surreal shim on ${port}`));
