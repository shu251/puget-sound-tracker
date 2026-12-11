// Whale reports from Acartia, shared by both pages.
function kmBetween(a, b) {
  const rad = d => d * Math.PI / 180;
  const h = Math.sin(rad(b.lat - a.lat) / 2) ** 2 +
    Math.cos(rad(a.lat)) * Math.cos(rad(b.lat)) * Math.sin(rad(b.lon - a.lon) / 2) ** 2;
  return 2 * 6371 * Math.asin(Math.sqrt(h));
}

// Reports of the same kind that are close in time and place are treated as one group:
// no more than 90 minutes apart, and within 2 km plus 10 km per hour of the gap.
// The merged entry keeps the latest time and position, and the largest count.
function mergeWhales(list) {
  const groups = [];
  for (const s of [...list].sort((a, b) => a.t - b.t)) {
    const match = groups.find(g => {
      const hours = (s.t - g.t) / 3600000;
      return g.name === s.name && hours <= 1.5 && kmBetween(g, s) <= 2 + 10 * hours;
    });
    if (!match) { groups.push({ ...s, reports: 1 }); continue; }
    Object.assign(match, { t: s.t, lat: s.lat, lon: s.lon, url: s.url || match.url,
      count: Math.max(match.count, s.count), reports: match.reports + 1 });
  }
  return groups;
}

// Merged reports within maxKm of obs and no older than maxAge (milliseconds).
// Acartia "created" has no time zone; its server stamps are UTC, so read it as UTC.
async function fetchWhales(obs, maxKm, maxAge) {
  const r = await fetch("https://acartia.io/api/v1/sightings/current", { cache: "no-store" });
  if (!r.ok) throw new Error(r.status);
  const list = (await r.json()).map(x => ({
    name: x.type || "Marine mammal",
    t: Date.parse(String(x.created).replace(" ", "T") + "Z"),
    lat: Number(x.latitude), lon: Number(x.longitude),
    count: Number(x.no_sighted) || 0,
    url: /^https:\/\//.test(x.photo_url || "") ? x.photo_url : null
  })).filter(s => Number.isFinite(s.t) && Date.now() - s.t <= maxAge && kmBetween(obs, s) <= maxKm);
  return mergeWhales(list);
}
