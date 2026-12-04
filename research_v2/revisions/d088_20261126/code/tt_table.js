// D-085: local OSRM table (MLD) for all roster sites, one speed profile. No network use.
// Usage (from research_v2): node code/tt_table.js P1
// Input: results/travel_time_v1/snap_points.csv (attachment points; raw coordinate if unsnapped).
// Output: results/travel_time_v1/matrix_<P>.csv (origin,destination,duration_s,distance_m) for pairs <= 60 km straight line,
//         results/travel_time_v1/osrm_waypoints_<P>.csv (OSRM snap distance per site).
const fs = require('fs');
const path = require('path');
const P = process.argv[2];
const root = path.resolve(__dirname, '..');
const OSRM = require(path.join(root, 'tools/osrm_26.10.0/bin/binding_napi_v8/node_osrm.node')).OSRM;
const osrm = new OSRM({ path: path.join(root, `tools/osrm_26.10.0/build_${P}/portugal.osrm`), algorithm: 'MLD' });
const out = path.join(root, 'results/travel_time_v1');
const lines = fs.readFileSync(path.join(out, 'snap_points.csv'), 'utf8').trim().split(/\r?\n/);
const hdr = lines[0].split(',');
const col = (n) => hdr.indexOf(n);
const sites = lines.slice(1).map((l) => {
  const f = l.split(',');
  const sl = parseFloat(f[col('snap_lat')]), so = parseFloat(f[col('snap_lon')]);
  const lat = parseFloat(f[col('lat')]), lon = parseFloat(f[col('lon')]);
  const useSnap = Number.isFinite(sl) && Number.isFinite(so);
  return { id: f[col('research_site_id')], lat, lon, qlat: useSnap ? sl : lat, qlon: useSnap ? so : lon, input: useSnap ? 'km_attachment' : 'raw_coordinate' };
});
const coords = sites.map((s) => [s.qlon, s.qlat]);
const hav = (a, b) => {
  const R = 6371008.8, r = Math.PI / 180;
  const dl = (b.lat - a.lat) * r, dn = (b.lon - a.lon) * r;
  const h = Math.sin(dl / 2) ** 2 + Math.cos(a.lat * r) * Math.cos(b.lat * r) * Math.sin(dn / 2) ** 2;
  return 2 * R * Math.asin(Math.sqrt(h));
};
const all = [...Array(sites.length).keys()];
const ws = fs.createWriteStream(path.join(out, `matrix_${P}.csv`));
ws.write('origin,destination,straight_m,duration_s,distance_m\n');
const table = (opts) => new Promise((res, rej) => osrm.table(opts, (e, r) => (e ? rej(e) : res(r))));
(async () => {
  const t0 = Date.now(); let written = 0, missing = 0;
  let wp = null;
  for (let s = 0; s < sites.length; s += 100) {
    const src = all.slice(s, s + 100);
    const r = await table({ coordinates: coords, sources: src, destinations: all, annotations: ['duration', 'distance'] });
    if (!wp) wp = r.destinations;
    src.forEach((i, si) => {
      for (let j = 0; j < sites.length; j++) {
        if (i === j) continue;
        const sm = hav(sites[i], sites[j]);
        if (sm > 60000) continue;
        const d = r.durations[si][j], m = r.distances[si][j];
        if (d === null || m === null) missing++;
        ws.write(`${sites[i].id},${sites[j].id},${sm.toFixed(1)},${d === null ? '' : d.toFixed(1)},${m === null ? '' : m.toFixed(1)}\n`);
        written++;
      }
    });
    if (s % 1000 === 0) console.log(P, s, 'sources', ((Date.now() - t0) / 1000).toFixed(0), 's');
  }
  ws.end();
  const w = ['research_site_id,input,osrm_snap_distance_m,osrm_name'];
  wp.forEach((p, i) => w.push(`${sites[i].id},${sites[i].input},${p.distance.toFixed(2)},"${(p.name || '').replace(/"/g, "'")}"`));
  fs.writeFileSync(path.join(out, `osrm_waypoints_${P}.csv`), w.join('\n') + '\n');
  console.log(JSON.stringify({ profile: P, pairs_written: written, missing_routes: missing, seconds: (Date.now() - t0) / 1000 }));
})().catch((e) => { console.error(e); process.exit(1); });
