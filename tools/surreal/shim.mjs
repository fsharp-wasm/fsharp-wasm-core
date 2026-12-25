// A server for `POST /sql` over the embedded SurrealDB engine of Node: the body is run as SurrealQL, and the answer has the shape of the real server's: an array with one
// `{ time, status, result | detail }` for each statement.  What it checks is the SurrealQL that FSharp.Wasm.Store sends, in a real engine, and what a browser and a server say to each other
// around it: the namespace and the database come in the headers of every request (a request without them is refused as the server refuses it), `SURREAL_TOKEN` makes it want that bearer token,
// and it answers the preflight of a browser (CORS) so that a page on another origin can use it.  The HTTP of a real server beyond that (its other refusals, its TLS) is not here.
//   node shim.mjs [port]        SURREAL_TOKEN=secret node shim.mjs 8123
import http from 'node:http';
import { Surreal } from 'surrealdb';
import { createNodeEngines } from '@surrealdb/node';

const db = new Surreal({ engines: createNodeEngines() });
await db.connect('mem://');
const port = Number(process.argv[2] ?? 8123);
const token = process.env.SURREAL_TOKEN ?? '';
const json = (v) => JSON.stringify(v, (_, x) => (typeof x === 'bigint' ? Number(x) : x));
const cors = { 'access-control-allow-origin': '*', 'access-control-allow-headers': 'authorization, content-type, accept, surreal-ns, surreal-db, ns, db', 'access-control-allow-methods': 'POST, OPTIONS' };
const reply = (res, status, body) => { res.writeHead(status, { 'content-type': 'application/json', ...cors }); res.end(json(body)); };
let using = '';
const use = async (namespace, database) => {
  if (using === `${namespace}/${database}`) return;
  await db.use({ namespace, database });
  using = `${namespace}/${database}`;
};

http.createServer(async (req, res) => {
  if (req.method === 'OPTIONS') { res.writeHead(204, cors); res.end(); return; }
  if (req.method !== 'POST' || req.url !== '/sql') { reply(res, 404, { code: 404, description: 'not found' }); return; }
  if (token && req.headers.authorization !== `Bearer ${token}`) { reply(res, 401, { code: 401, details: 'Authentication failed', description: 'There was a problem with authentication', information: 'There was a problem with authentication' }); return; }
  const namespace = req.headers['surreal-ns'] ?? req.headers.ns;
  const database = req.headers['surreal-db'] ?? req.headers.db;
  if (!namespace || !database) { reply(res, 400, { code: 400, details: 'Request problems detected', description: 'There was a problem with your request', information: 'Specify a namespace and a database to use' }); return; }
  let body = '';
  for await (const chunk of req) body += chunk;
  try {
    await use(namespace, database);
    const responses = await db.query(body).responses();
    reply(res, 200, responses.map((r) => (r.success ? { time: '1ms', status: 'OK', result: r.result } : { time: '1ms', status: 'ERR', detail: r.error?.message ?? String(r.error) })));
  } catch (e) {
    reply(res, 400, { code: 400, details: 'Request problems detected', description: String(e?.message ?? e), information: String(e?.message ?? e) });
  }
}).listen(port, '127.0.0.1', () => console.log(`surreal shim on ${port}`));
