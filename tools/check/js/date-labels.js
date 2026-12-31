// date labels
const start = Date.UTC(2026, 0, 28);
for (let i = 0; i < 6; i++) { const d = new Date(start + i * 86400000);
  console.log(d.toISOString().slice(0, 10), d.toLocaleDateString('en-US', {timeZone: 'UTC'}), d.toLocaleDateString('en-US', {month: 'short', day: 'numeric', timeZone: 'UTC'}), d.toLocaleDateString('en-US', {weekday: 'short', timeZone: 'UTC'}), d.getUTCDay()); }
const d = new Date(start); d.setUTCMonth(d.getUTCMonth() + 1); console.log(d.toISOString(), d.getTime() - start);
