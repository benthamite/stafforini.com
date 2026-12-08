// The preparedness model engine. See MODEL.md for what it computes and why.
//
// It has no dependencies and runs unchanged in the browser and under Node.
// Entry points:
//   rank(data, settings)              the ordered list, on median parameters
//   robustness(data, settings, order) how sure each entry's ratio is
//   defaultSettings(data)

const Z95 = 1.6448536269514722;
const Z90 = 1.2815515655446004;
const Z99 = 2.3263478740408408;

// ---------------------------------------------------------------------------
// Numbers with uncertainty
// ---------------------------------------------------------------------------

function isTriple(x) {
  return x !== null && typeof x === 'object' && typeof x.lo === 'number'
    && typeof x.mid === 'number' && typeof x.hi === 'number';
}

// Value of a {lo, mid, hi} triple at standard-normal deviate z. lo and hi are
// the 5th and 95th percentiles. Positive quantities are spread on a log scale,
// separately on each side of the median; quantities that can be zero are
// spread linearly. An optional `max` caps the result (shares, probabilities).
function drawTriple(t, z) {
  let v = t.mid;
  if (z !== 0) {
    const zz = Math.max(-2.5, Math.min(2.5, z)) / Z95;
    if (t.lo > 0 && t.mid > 0) {
      v = t.mid * Math.exp(zz * (zz > 0 ? Math.log(t.hi / t.mid) : Math.log(t.mid / t.lo)));
    } else {
      v = Math.max(0, t.mid + zz * (zz > 0 ? t.hi - t.mid : t.mid - t.lo));
    }
  }
  return t.max !== undefined ? Math.min(t.max, v) : v;
}

// The average of a triple under the same spread: what the quantity is worth
// in expectation. For a quantity whose high end lies far above its middle,
// this is well above the middle.
function meanTriple(t) {
  const n = 64;
  let sum = 0;
  for (let i = 0; i < n; i++) sum += drawTriple(t, normInv((i + 0.5) / n));
  return sum / n;
}

// Replace every triple in `data` by a number. `draw` returns a standard-normal
// deviate per parameter, or is null for medians; with `mean`, each triple is
// replaced by its average instead. The steps of one curve share a deviate, so
// a sampled curve keeps its shape.
function resolveModel(data, draw, mean = false) {
  const walk = (node, shared) => {
    if (Array.isArray(node)) return node.map((x) => walk(x, shared));
    if (node === null || typeof node !== 'object') return node;
    if (isTriple(node)) {
      const v = mean ? meanTriple(node) : drawTriple(node, shared !== undefined ? shared : (draw ? draw() : 0));
      return 'fromDay' in node ? { fromDay: node.fromDay, v } : v;
    }
    const out = {};
    for (const [k, v] of Object.entries(node)) {
      if (k === 'steps' && Array.isArray(v)) {
        const z = draw ? draw() : 0;
        out[k] = v.map((s) => walk(s, z));
      } else if (k === 'chance' && v) {
        // Not a triple: its middle is a considered figure to be used as it
        // stands, also when ranking on averages. It carries its own draw.
        out[k] = { ...v, z: draw ? draw() : 0 };
      } else if ((k === 'pWindow' || k === 'expectedIncidents' || k === 'occurrences' || k === 'pAtLeastOne') && shared === undefined && v && !isTriple(v)) {
        // A cause's chances over one, two and three years share a draw: a
        // world in which it is likelier over one year is one in which it is
        // likelier over three.
        out[k] = walk(v, draw ? draw() : 0);
      } else out[k] = walk(v, shared);
    }
    return out;
  };
  return walk(data, undefined);
}

function mulberry32(seed) {
  let a = seed >>> 0;
  return () => {
    a = (a + 0x6D2B79F5) | 0;
    let t = Math.imul(a ^ (a >>> 15), 1 | a);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

function normalFrom(rng) {
  return () => {
    const u = Math.max(1e-12, rng());
    return Math.sqrt(-2 * Math.log(u)) * Math.cos(2 * Math.PI * rng());
  };
}

// Inverse of the standard normal distribution function (Acklam's algorithm).
function normInv(p) {
  const a = [-39.69683028665376, 220.9460984245205, -275.9285104469687, 138.357751867269, -30.66479806614716, 2.506628277459239];
  const b = [-54.47609879822406, 161.5858368580409, -155.6989798598866, 66.80131188771972, -13.28068155288572];
  const c = [-0.007784894002430293, -0.3223964580411365, -2.400758277161838, -2.549732539343734, 4.374664141464968, 2.938163982698783];
  const d = [0.007784695709041462, 0.3224671290700398, 2.445134137142996, 3.754408661907416];
  if (p <= 0) return -Infinity;
  if (p >= 1) return Infinity;
  if (p < 0.02425) {
    const q = Math.sqrt(-2 * Math.log(p));
    return (((((c[0] * q + c[1]) * q + c[2]) * q + c[3]) * q + c[4]) * q + c[5]) / ((((d[0] * q + d[1]) * q + d[2]) * q + d[3]) * q + 1);
  }
  if (p > 1 - 0.02425) return -normInv(1 - p);
  const q = p - 0.5;
  const r = q * q;
  return (((((a[0] * r + a[1]) * r + a[2]) * r + a[3]) * r + a[4]) * r + a[5]) * q / (((((b[0] * r + b[1]) * r + b[2]) * r + b[3]) * r + b[4]) * r + 1);
}

// A risk of death cannot exceed certainty. Micromorts added up over a long
// exposure are converted to the chance of dying at least once.
const saturate = (micromorts) => 1e6 * (1 - Math.exp(-micromorts / 1e6));

// ---------------------------------------------------------------------------
// Events
// ---------------------------------------------------------------------------

// Severity strata: [quantile, weight]. Denser toward the severe end, where
// most of the harm is.
function makeStrata(segments) {
  const out = [];
  for (const [from, to, n] of segments) {
    const w = (to - from) / n;
    for (let i = 0; i < n; i++) out.push([from + (i + 0.5) * w, w]);
  }
  return out;
}
const STRATA = makeStrata([[0, 0.5, 2], [0.5, 0.9, 4], [0.9, 0.99, 6], [0.99, 0.999, 4], [0.999, 1, 2]]);
// The page works with fewer events (`quick`): fewer severities, and one part
// for what falls after the end of the window. Its scores are within 1 to 2.5%
// of the full calculation on average, and up to about 20% off for single items
// far from the starting settings (test/quick.test.mjs).
const QUICK = {
  strata: [[0.4, 0.7], [0.83, 0.25], [0.975, 0.05]],
  // The days on which it considers leaving home.
  offsets: [0, 7],
  // An event shorter than this share of the window is taken to fall inside it.
  minShare: 0.15,
  // The share of each hazard's harm that its least important events may make
  // up and be left out.
  drop: 0.02,
  // See `lag`.
  lag: 1.2,
  // Items whose benefit is below this share of their cost are not ranked
  // against one another round by round.
  stop: 0.5,
};

// Length in days of a window at quantile u of its own distribution, from its
// 50th, 90th and 99th percentiles. Interpolates on a log scale against the
// normal deviate. Beyond the 99th percentile, which is as far as the research
// goes, the slope is extended only to one and a half times that percentile.
function windowDays(d, u) {
  const z = normInv(u);
  const cap = Math.min(1095, 1.5 * d.p99);
  let v;
  if (d.p50 > 0) {
    const l50 = Math.log(d.p50), l90 = Math.log(Math.max(d.p90, d.p50)), l99 = Math.log(Math.max(d.p99, d.p90, d.p50));
    v = Math.exp(z <= Z90 ? l50 + (l90 - l50) * z / Z90 : l90 + (l99 - l90) * (z - Z90) / (Z99 - Z90));
  } else {
    v = z <= Z90 ? d.p90 * z / Z90 : d.p90 + (d.p99 - d.p90) * (z - Z90) / (Z99 - Z90);
  }
  return Math.max(0, Math.min(cap, v));
}

// Cumulative value of a step curve over the first `days` unmet days.
// steps: [{fromDay, v}], each rate applying from that day until the next step.
function cumulative(steps, days) {
  let total = 0;
  for (let i = 0; i < steps.length; i++) {
    const from = steps[i].fromDay - 1;
    if (days <= from) break;
    const to = i + 1 < steps.length ? steps[i + 1].fromDay - 1 : Infinity;
    total += steps[i].v * (Math.min(days, to) - from);
  }
  return total;
}

// Days on which leaving is considered, counted from the earliest feasible day.
const LEAVE_OFFSETS = [0, 1, 2, 4, 7, 14, 30, 90];
const NO_SCALE = Object.freeze({});
const J = LEAVE_OFFSETS.length + 1; // option 0 is "stay"

const AGES = ['age75plus', 'age60to74', 'adult', 'child'];
const FLAGS = ['powerDependent', 'criticalDrug', 'limitedMobility'];
const AGE_LABELS = { child: 'under 15', adult: '15–59', age60to74: '60–74', age75plus: '75 or over' };

// The members of the household. Settings give them one by one (`people`);
// older settings give counts (`household`), which are turned into people.
function peopleOf(settings) {
  let list;
  if (Array.isArray(settings.people) && settings.people.length) {
    list = settings.people.map((p) => {
      const age = AGES.includes(p.age) ? p.age : 'adult';
      return {
        ...p, age,
        flags: {
          powerDependent: !!p.powerDependent, criticalDrug: !!p.criticalDrug, limitedMobility: !!p.limitedMobility,
          onMedication: !!(p.onMedication || p.criticalDrug), infant: age === 'child' && !!p.infant,
        },
      };
    });
  } else {
    const h = settings.household || {};
    const counts = { age75plus: h.age75plus || 0, age60to74: h.age60to74 || 0, adult: h.adults || 0, child: h.children || 0 };
    list = [];
    for (const age of AGES) for (let i = 0; i < counts[age]; i++) list.push({ age, flags: {} });
    // Conditions are assigned to the oldest members first.
    const mark = (flag, n) => { for (let i = 0; i < Math.min(list.length, n || 0); i++) list[i].flags[flag] = true; };
    for (const f of FLAGS) mark(f, h[f]);
    mark('onMedication', Math.max(h.onMedication || 0, h.criticalDrug || 0));
    // Infants are the youngest children.
    for (let i = 0; i < Math.min(counts.child, h.infants || 0); i++) list[list.length - 1 - i].flags.infant = true;
  }
  return list.map((p, index) => ({ ...p, index, key: p.id !== undefined ? String(p.id) : String(index + 1), label: p.name || `person ${index + 1}` }));
}

// Present value of one a year for n years at rate r.
const annuity = (r, n) => (n <= 0 ? 0 : r > 0 ? (1 - Math.pow(1 + r, -n)) / r : n);

// What each member's time is worth (MODEL.md, section 7). The list values
// one thing: productive hours kept before the end of the window, at the
// member's hour value. A member who works (`hoursPerYear` above zero; a
// child's default is zero) loses hours by dying, by illness and on days a
// need is unmet. A member who does not work counts only through the workers:
// a share (`careShare`) of each of their bad days costs a worker's day.
// - `hour`: the value of the member's productive hour;
// - `ownHd`, `ownDv`: their own productive hours, and their value, per
//   calendar day (zero for a member who does not work);
// - `hd`, `dv`: the hours, and the value, that a wholly lost day of theirs
//   costs the household's workers (their own, or the care share of a worker's);
// - `hv`: what an hour they spend preparing costs, before the share of
//   preparation time that is taken from work.
function valuePeople(people, ctx) {
  const { timeValue, hoursPerYear, careShare } = ctx;
  for (const p of people) {
    p.hour = p.hourValue > 0 ? p.hourValue : timeValue;
    const hpy = typeof p.hoursPerYear === 'number' && p.hoursPerYear >= 0 ? p.hoursPerYear : (p.age === 'child' ? 0 : hoursPerYear);
    p.hoursYear = hpy;
    p.worker = hpy > 0;
    p.ownHd = hpy / 365;
    p.ownDv = p.hour * p.ownHd;
    p.hd = p.ownHd; p.dv = p.ownDv;
    p.hv = p.worker ? p.hour : 0;
  }
  const workers = people.filter((p) => p.worker);
  if (workers.length) {
    const hd = workers.reduce((a, p) => a + p.ownHd, 0) / workers.length;
    const dv = workers.reduce((a, p) => a + p.ownDv, 0) / workers.length;
    for (const p of people) if (!p.worker) { p.hd = careShare * hd; p.dv = careShare * dv; }
  }
  return people;
}

function multiplier(mults, person, kind) {
  if (!mults) return 1;
  let x = 1;
  const a = mults[person.age];
  if (a && a[kind] !== undefined) x *= a[kind];
  for (const f of FLAGS) {
    if (person.flags[f] && mults[f] && mults[f][kind] !== undefined) x *= mults[f][kind];
  }
  return x;
}

function holds(condition, settings, people) {
  const s = settings;
  const any = (flag) => people.some((p) => p.flags[flag]);
  switch (condition) {
    case 'house': return s.dwelling === 'house';
    case 'apartment': return s.dwelling === 'apartment';
    case 'car': return !!s.car;
    case 'infant': return any('infant');
    case 'pet': return ((s.household && s.household.pets) || 0) > 0;
    case 'powerDependent': return any('powerDependent');
    case 'criticalDrug': return any('criticalDrug');
    case 'onMedication': return any('onMedication');
    case 'age60plus': return people.some((p) => p.age === 'age60to74' || p.age === 'age75plus');
    case 'livesAlone': return people.length === 1;
    case 'severalPeople': return people.length > 1;
    case 'airConditioning': return !!s.airConditioning;
    case 'noAirConditioning': return !s.airConditioning;
    case 'allElectric': return s.cooking !== 'gas' && s.heating !== 'gas';
    default: return !!(s.ticks && s.ticks[condition]);
  }
}

// A long outage is not cold, or hot, on every one of its days: at most one
// season's worth in each year it lasts.
const seasonDays = (days, season) => Math.min(days, season * Math.ceil(days / 365));

// What each raw window means for this household's needs. `win` holds the
// event's window lengths in days; `state` is 'cold', 'hot' or 'mild'.
function deriveGaps(win, state, settings) {
  const power = win.power || 0;
  const gas = win.gas || 0;
  const water = win.water || 0;
  const food = win.food || 0;
  // In a building that pumps its water, the tap fails with the grid; the
  // household can buy water once shops are reachable, a day after they open.
  const pumped = settings.pumpedWater ? Math.min(power, food + 1) : 0;
  const tap = Math.max(water, pumped);
  let heatLoss = 0;
  if (state === 'cold') {
    if (settings.heating === 'electric') heatLoss = power;
    else if (settings.heating === 'gas') heatLoss = Math.max(power, gas);
    heatLoss = seasonDays(heatLoss, 120);
  }
  let cooling = 0;
  if (state === 'hot') {
    const heat = win.heat !== undefined ? win.heat : seasonDays(power, 90);
    cooling = settings.airConditioning ? Math.min(power, heat) : (win.heat || 0);
  }
  return {
    water: tap,
    shareTreatable: tap > 0 ? (win.shareTreatable || 0) * water / tap : 0,
    food,
    cookOut: settings.cooking === 'gas' ? gas : power,
    warmth: heatLoss,
    cooling,
    power,
    comms: win.comms || 0,
    medication: win.medication || 0,
    emergencyCare: win.emergencyCare || 0,
    sanitation: Math.max(win.sanitation || 0, settings.pumpedWater ? power : 0),
    payments: win.payments || 0,
    // Windows of the causes (research/window/): a service or freedom lost
    // for a number of days, each with a need of its own.
    fuel: win.fuel || 0,
    movement: win.movement || 0,
    income: win.income || 0,
    reliableInformation: win.reliableInformation || 0,
    // The period after an awakening, in which the member could work at full
    // stretch.
    fullStretch: win.fullStretch || 0,
  };
}

// The window that opens each gap, where the two have different names: a
// scenario's `workLossScale` on a window scales the work lost through the
// needs it opens.
const GAP_WINDOW = { warmth: 'power', cooling: 'power', cookOut: 'power' };

function crf(r, years) {
  if (!(years > 0)) return 1;
  return r > 0 ? r / (1 - Math.pow(1 + r, -years)) : 1 / years;
}

// ---------------------------------------------------------------------------
// The window before superintelligence
// ---------------------------------------------------------------------------
//
// The list is for readers who expect superintelligence in about two years:
// the data give the window's possible lengths in years and their weights
// (`window.horizons`, `window.weights`). Nothing after the end of the window
// counts. For each length H the engine works out the harm an addition averts
// within the window and what it costs within the window, and an addition's
// ratio is the weighted harm averted over the weighted cost.
//
// A hazard AI does not drive keeps its yearly probability, and is expected
// p x H times in a window of H years. A form of a cause (a hazard marked
// `window`) carries the chance of at least one occurrence in the country
// within H years (`pWindow`) and the share of households an occurrence
// reaches, or, where it can strike a household repeatedly, the expected
// number of incidents in H years (`expectedIncidents`). A form that can
// occur in the country several times gives instead the expected number of
// occurrences of each scenario in H years (`occurrences`); each is an event
// of its own, met with the stores full.
//
// An occurrence starts at some point in the window, and whatever it does
// after the window's end is left out: a window's days and an exposure's harm
// are cut there. The start is spread evenly over the window unless the data
// give the share of a two-year window's chance that falls in its last year.

// A form's chance over two years may be given as a best figure with the two
// ends of its range (`chance`). The reader's view of the risks (`riskView`,
// from -1, optimistic, to 1, pessimistic) moves it from the best figure
// towards one end, in equal steps of log-odds. `z` is a sampled deviate.
function chanceAt(c, view = 0, z = 0) {
  const logit = (p) => Math.log(p / (1 - p));
  const v = Math.max(-1, Math.min(1, Number(view) || 0));
  const part = (t) => (t > 0 ? t * (logit(c.hi) - logit(c.best)) : t * (logit(c.best) - logit(c.lo)));
  const zz = Math.max(-2.5, Math.min(2.5, z)) / Z95;
  if (v === 0 && zz === 0) return c.best;
  return 1 / (1 + Math.exp(-(logit(c.best) + part(v) + part(zz))));
}
// The form with its chance over each window length, at a constant rate.
function withChance(h, view, horizons) {
  if (!h.chance) return h;
  const p = chanceAt(h.chance, view, h.chance.z);
  const { occurrences, expectedIncidents, ...rest } = h;
  return { ...rest, pWindow: Object.fromEntries([...new Set([2, ...horizons])].map((H) => [String(H), H === 2 ? p : 1 - Math.pow(1 - p, H / 2)])) };
}

// The expected occurrences of a form in a window, over its scenarios.
const occTotal = (h, key) => Object.values(h.occurrences[key] || {}).reduce((a, b) => a + b, 0);

function windowOf(m) {
  const w = m.window;
  if (!w || !Array.isArray(w.horizons) || !w.horizons.length) return null;
  const weights = Array.isArray(w.weights) && w.weights.length === w.horizons.length ? w.weights : w.horizons.map(() => 1);
  const total = weights.reduce((a, b) => a + b, 0);
  return { horizons: w.horizons, weights: weights.map((x) => x / total), startYear: w.startYear };
}

// The share of onsets in each year of a window of H years, counted back from
// its end (the first figure is the last year). With `lastYearShare` s, each
// year stands to the one before it as s stands to 1 - s.
function onsetYears(H, lastYearShare) {
  const n = Math.max(1, Math.ceil(H - 1e-9));
  const s = lastYearShare;
  if (n === 1 || !(s > 0 && s < 1)) return new Array(n).fill(1 / n);
  const g = s / (1 - s);
  const w = [];
  for (let k = 0; k < n; k++) w.push(Math.pow(g, n - 1 - k));
  const t = w.reduce((a, b) => a + b, 0);
  return w.map((x) => x / t);
}

// The chance that an occurrence starts between `a` and `b` days before the
// end of the window.
function onsetMass(years, a, b) {
  let m = 0;
  for (let k = 0; k < years.length; k++) {
    const lo = Math.max(a, 365 * k), hi = Math.min(b, 365 * (k + 1));
    if (hi > lo) m += years[k] * (hi - lo) / 365;
  }
  return m;
}
// The average number of days left in the window when an occurrence starts,
// among those that start between `a` and `b` days before its end.
function onsetMean(years, a, b) {
  let m = 0, t = 0;
  for (let k = 0; k < years.length; k++) {
    const lo = Math.max(a, 365 * k), hi = Math.min(b, 365 * (k + 1));
    if (hi > lo) { const w = years[k] * (hi - lo) / 365; m += w; t += w * (lo + hi) / 2; }
  }
  return m > 0 ? t / m : (a + Math.min(b, 365 * years.length)) / 2;
}

// An event whose longest part is under this share of the window is taken to
// fall wholly inside it; a longer one is split by how much of it does.
const ONSET_MIN_SHARE = 0.02;
const ONSET_SLICES = 4;

// ---------------------------------------------------------------------------
// The world: one resolved model applied to one household
// ---------------------------------------------------------------------------

function buildWorld(m, settings, quick = false) {
  const P = m.parameters;
  const loc = settings.location;
  const over = settings.parameters || {};
  // A country with figures of its own replaces some of the preset's
  // (data/countries.mjs, research/countries/).
  const country = settings.country && m.countries && m.countries[settings.country] ? m.countries[settings.country].values : null;
  const cv = (field) => (country && country[field] !== undefined && country[field] !== null ? country[field] : undefined);
  const pick = (id) => {
    if (over[id] !== undefined && over[id] !== null) return over[id];
    if (cv(id) !== undefined) return cv(id);
    const x = P[id];
    return x !== null && typeof x === 'object' ? (x[loc] !== undefined ? x[loc] : x[settings.dwelling]) : x;
  };
  const timeValue = pick('timeValueUsdPerHour');
  const rate = pick('realDiscountRate');
  const storage = pick('storageCostUsdPerLitreYear');
  const priceIndex = pick('priceIndex') || 1;
  const homePresence = pick('homePresence') === undefined ? 1 : pick('homePresence');
  // The share of the time spent preparing that would otherwise be work.
  const prepShare = typeof settings.prepWorkShare === 'number' && settings.prepWorkShare >= 0 ? Math.min(1, settings.prepWorkShare)
    : (pick('prepWorkShare') === undefined ? 0.5 : pick('prepWorkShare'));

  // The window's lengths and their weights; without a window, one "length"
  // of a year with no end, in which everything is a yearly expectation.
  const win = windowOf(m);
  const HZ = win ? win.horizons : [null];
  const HW = win ? win.weights : [1];
  const nHz = HZ.length;
  // Per-year amounts over a window: summed over its years.
  const yearsOf = (H) => (H === null ? 1 : H);
  const meanYears = HZ.reduce((a, H, n) => a + HW[n] * yearsOf(H), 0);

  // A day of ordinary spending, for a reserve of money given in days of it.
  const earnings = pick('yearlyEarningsUsd') || 0;
  // A full working day, in calendar days of a member's hours (their hours
  // are spread evenly over the year).
  const dayPerWorkDay = 365 / (pick('workingDaysPerYear') || 225);
  const spendingShare = pick('spendingShareOfEarnings') === undefined ? 0.8 : pick('spendingShareOfEarnings');

  const people = peopleOf(settings);
  const nPeople = people.length;
  const NP1 = nPeople + 1; // per-person slots, then one for the household as a whole
  const careShare = pick('spillover.careShare') === undefined ? 0.3 : pick('spillover.careShare');
  const deathWorkDays = pick('spillover.deathWorkDays') === undefined ? 40 : pick('spillover.deathWorkDays');
  valuePeople(people, { timeValue, hoursPerYear: pick('hoursPerYear') || 1800, careShare });
  // Without a window, a death is taken to cost this many years of the
  // member's work (one, unless the data say otherwise).
  const NO_WINDOW_DAYS = 365 * (pick('deathYearsWithoutWindow') === undefined ? 1 : pick('deathYearsWithoutWindow'));
  const workers = people.filter((q) => q.worker);
  // What a member's death costs, in dollars and in productive hours, when
  // `rem` days of the window are left: their own hours until its end, and
  // the days the other workers of the household lose to it. `segs` lists the
  // periods after a catastrophe in which an hour is worth more, each as
  // [what an hour is worth beyond 1, days from the start]: hours inside a
  // period count that much more in dollars.
  const othersOf = people.map((q) => {
    const others = workers.filter((x) => x !== q);
    const n = others.length || 1;
    return { dv: others.reduce((a, x) => a + x.ownDv, 0) / n, hd: others.reduce((a, x) => a + x.ownHd, 0) / n };
  });
  // Some other event may awaken the public at any time in the window, so an
  // hour of it is worth more than an ordinary one on average: by the chance
  // of an awakening from any cause, times what its period adds, over the
  // window. It applies to every hour lost in an event that does not itself
  // awaken, the hours after a death among them, as a period without end.
  // Where the forms say what their own awakenings do, it comes from them:
  // each form's chance of one times what its period adds, scaled down so that
  // together they count the first awakening only.
  const wakers = m.awakening ? Object.values(m.hazards).filter((h) => h.awakened && h.chance && h.awakens > 0) : [];
  // `firstAwk` is that scale: an event awakens only a public that no earlier
  // one has awakened.
  let background = 0, firstAwk = 1;
  if (wakers.length) {
    firstAwk = 0;
    HZ.forEach((H, n) => {
      if (H === null) { firstAwk += HW[n]; return; }
      const T = 365 * H;
      let none = 1, sum = 0, gain = 0;
      for (const h of wakers) {
        const p = withChance(h, settings.riskView, [H]).pWindow[String(H)] * h.awakens, D = Math.min(h.awakened.days, T);
        none *= 1 - p; sum += p; gain += p * (h.awakened.multiplier - 1) * (D - D * D / (2 * T)) / T;
      }
      const first = sum > 0 ? (1 - none) / sum : 1;
      firstAwk += HW[n] * first;
      background += HW[n] * gain * first;
    });
  }
  const anyAwk = m.awakening && m.awakening.days > 0 && m.awakening.pAtLeastOne ? m.awakening : null;
  if (!wakers.length && anyAwk) background = HZ.reduce((a, H, n) => {
    if (H === null) return a;
    // Days of the period that fall inside the window, onsets spread evenly.
    const T = 365 * H, D = Math.min(anyAwk.days, T);
    return a + HW[n] * (anyAwk.pAtLeastOne[String(H)] || 0) * (anyAwk.multiplier - 1) * (D - D * D / (2 * T)) / T;
  }, 0);
  const NOSEG = background ? [[background, Infinity]] : [];
  const deathOf = (t, rem, segs) => {
    const q = people[t], o = othersOf[t];
    const raised = (d) => { let x = d; for (const [ex, D] of segs) x += ex * Math.min(d, D); return x; };
    const D = Math.min(deathWorkDays, rem);
    return [q.ownDv * raised(rem) + o.dv * raised(D), q.ownHd * rem + o.hd * D];
  };
  // A member's value against a risk of death spread evenly over the window,
  // per micromort: for choices made before any event (rationing food).
  const midRem = (H) => (H === null ? NO_WINDOW_DAYS : 365 * H / 2);
  people.forEach((q, t) => { q.v = 1e-6 * HZ.reduce((a, H, n) => a + HW[n] * deathOf(t, midRem(H), NOSEG)[0], 0); });
  // Time spent on something the household shares is taken to be spent by
  // the member whose hour is valued least; on something one member owns, by
  // that member.
  const grown = people.filter((p) => p.age !== 'child');
  // Only a member who works gives up work to prepare.
  const sharedHour = workers.length ? Math.min(...workers.map((p) => p.hv)) : 0;
  // The holder of a skill (first aid, CPR): the first member aged 15–59, or
  // the first member.
  const holder = Math.max(0, people.findIndex((p) => p.age === 'adult'));

  // ---- needs ----
  const needIds = Object.keys(m.needs);
  const K = needIds.length;
  const needIndex = Object.fromEntries(needIds.map((id, k) => [id, k]));
  const needs = needIds.map((id) => {
    const n = m.needs[id];
    // A need may apply to some people only, or to some households only.
    const who = n.if && !holds(n.if, settings, people) ? [] : people.filter((p) => !n.who || n.who === 'all' || (n.who === 'worker' ? p.worker : p.flags[n.who]));
    // Figures the research gives for this place in particular.
    const here = (n.byLocation && n.byLocation[loc]) || NO_SCALE;
    let baseline = (n.baselineIf || []).reduce((b, x) => (holds(x.if, settings, people) ? Math.max(b, x.days) : b), (here.baselineDays !== undefined ? here.baselineDays : n.baselineDays) || 0);
    // The reader may say how much they hold already (food in the kitchen).
    if (n.baselineSetting && settings[n.baselineSetting] !== undefined && settings[n.baselineSetting] !== null) baseline = Number(settings[n.baselineSetting]);
    const perHousehold = n.per === 'household';
    // Unmet needs count only for the share of time the household is at home
    // (`homePresence`, applied to the event as a whole); a need that reaches
    // a member wherever they are (`anywhere`) is raised to cancel it.
    const workLoss = ((here.workLoss !== undefined ? here.workLoss : n.workLoss) || 0) / (n.anywhere && homePresence > 0 ? homePresence : 1);
    // Where the loss changes in a long spell: the share of a day's work lost
    // on each unmet day, as a step curve.
    const laterLoss = here.workLossAfter || n.workLossAfter;
    const wSteps = workLoss > 0 && Array.isArray(laterLoss) && laterLoss.length
      ? [{ fromDay: 1, v: workLoss }, ...laterLoss.map((x) => ({ fromDay: x.fromDay, v: Math.min(1, x.v) }))] : null;
    // Each member's weights: hardship (not valued: the list counts productive
    // hours only), mortality multiplier, value of a micromort, and lost work
    // per unmet day.
    const members = who.map((p) => ({
      i: p.index,
      h: 0,
      x: multiplier(n.multipliers, p, 'mortality'),
      v: p.v,
      d: p.dv * workLoss,
      w: p.dv > 0 ? workLoss : 0,
    }));
    // What the household spends in a day, where a need is met with money
    // (an emergency fund covers days of spending).
    // On a day of lost income some money still comes in and spending is
    // cut, so a reserve drains at a share of ordinary spending
    // (`demandShare`).
    const spendingPerDay = spendingShare * earnings / 365 * (n.demandShare === undefined ? 1 : n.demandShare);
    const slot = new Int32Array(nPeople).fill(-1);
    members.forEach((x, j) => { slot[x.i] = j; });
    const cap = n.lateMultiplierCap;
    return {
      id,
      spec: n,
      count: who.length,
      members, slot, wSteps,
      H: members.reduce((s, x) => s + x.h, 0),
      D: members.reduce((s, x) => s + x.d, 0),
      VX: members.reduce((s, x) => s + x.v * x.x, 0),
      VXcap: members.reduce((s, x) => s + x.v * (cap ? Math.min(x.x, cap) : x.x), 0),
      V: members.reduce((s, x) => s + x.v, 0),
      demandPer: n.demandPerPersonDay !== undefined ? n.demandPerPersonDay : (n.demandPerHouseholdDay || 1),
      // A member valued for their work runs a laptop as well as a phone.
      demand: n.demandUnit === 'dailySpending' ? Math.max(1e-9, spendingPerDay) : n.demandPerPersonDay !== undefined
        ? who.reduce((s, p) => s + (p.worker && n.workerDemandPerPersonDay ? n.workerDemandPerPersonDay : n.demandPerPersonDay), 0)
        : (n.demandPerHouseholdDay || 1),
      leaveEnds: n.leaveEnds !== false,
      home: n.home !== false,
      personal: false,
      // Whether going without can kill at all.
      deadly: n.special === 'food' || !n.mortality || n.mortality.steps.some((x) => x.v > 0),
      baseline,
    };
  });

  const channelIds = Object.keys(m.channels || {});
  const channelIndex = Object.fromEntries(channelIds.map((id, c) => [id, c]));

  // ---- hazards and events ----
  const hazardIds = Object.keys(m.hazards);
  const hazards = [];
  // Items that open a way out of a hazard the household otherwise cannot
  // leave (`openExit`), by hazard.
  const exitsOf = {};
  for (const it of m.items) {
    if (!(it.conditions || []).every((c) => holds(c, settings, people))) continue;
    for (const fx of it.effects || []) {
      if (fx.type !== 'openExit') continue;
      for (const id of !fx.hazards || fx.hazards.includes('all') ? hazardIds : fx.hazards) (exitsOf[id] ||= []).push(fx);
    }
  }
  // Events: the hazard, the weight (expected occurrences, with the weight of
  // the window length), the length index, each need's unmet days, and the
  // exposures with the share of each that falls inside the window.
  const ev = { hz: [], w: [], pv: [], ph: [], gaps: [], wls: [], cookOut: [], powerOut: [], share: [], xs: [], xsc: [], seg: [], rem: [], away: [], si: [] };
  hazardIds.forEach((id) => {
    // A hazard may unfold differently in different places.
    const base = win ? withChance(m.hazards[id], settings.riskView, win.horizons) : m.hazards[id];
    const h = base.byLocation && base.byLocation[loc] ? { ...base, ...base.byLocation[loc] } : base;
    if (h.tickBox && !(settings.ticks && settings.ticks[h.tickBox])) return;
    let p;
    // Expected occurrences for the household, for each window length.
    let count;
    const custom = settings.probabilities && settings.probabilities[id];
    const form = !!h.window && win;
    if (form) {
      // A form of a cause. `p` is the household's chance over two years,
      // which is also what a reader's own figure replaces; the other
      // lengths keep their proportion to it.
      const at = (H) => {
        const key = String(H);
        if (h.expectedIncidents) return h.expectedIncidents[key] || 0;
        return (h.occurrences ? occTotal(h, key) : ((h.pWindow || {})[key] || 0)) * (h.householdShare === undefined ? 1 : h.householdShare);
      };
      const two = at(2);
      let factor = 1;
      // A country's own figure, where it has one, stands to the preset's
      // old yearly figure as its chance stands to the preset's.
      const own = cv(`${id}.probability`) !== undefined ? cv(`${id}.probability`) : cv(`${id}.forecast`);
      const was = h.legacyAnnual && (h.legacyAnnual[loc] !== undefined ? h.legacyAnnual[loc] : h.legacyAnnual.all);
      if (own !== undefined && was > 0) factor = own / was;
      if (custom !== undefined && custom !== null) factor = two > 0 ? custom / two : 0;
      const cap = h.expectedIncidents || h.occurrences ? Infinity : 1;
      p = custom !== undefined && custom !== null && !(two > 0) ? custom : Math.min(cap, two * factor);
      count = HZ.map((H) => (two > 0 ? Math.min(cap, at(H) * factor) : p * H / 2));
    } else if (custom !== undefined && custom !== null) p = custom;
    else {
      const outlook = settings.outlook;
      const byLoc = h.probability[loc] !== undefined ? h.probability[loc] : h.probability.all;
      p = byLoc === undefined ? 0 : (typeof byLoc === 'object' ? (byLoc[outlook] !== undefined ? byLoc[outlook] : byLoc.all) : byLoc);
      // A local hazard rated medium for the district counts at a fraction
      // of a zone's probability (data/config.mjs, cityRules).
      if (h.tickBox && settings.tickScale && settings.tickScale[h.tickBox] !== undefined) p *= settings.tickScale[h.tickBox];
      const own = cv(`${id}.probability`) !== undefined ? cv(`${id}.probability`) : cv(`${id}.${outlook}`);
      if (own !== undefined) p = own;
      p = Math.max(0, Math.min(1, p || 0));
    }
    if (!(p > 0)) return;
    // A hazard with a yearly probability is expected p x H times in H years;
    // one still awaiting its research on the window (`provisional`) has the
    // chance of at least one occurrence, 1 - (1 - p)^H.
    if (!count) count = HZ.map((H) => (H === null ? p : h.provisional ? 1 - Math.pow(1 - p, H) : p * H));
    const late = h.lateBuy && (h.warningDays || 0) >= 0.5 ? h.lateBuy : { staple: 0, specialty: 0 };
    const es = h.exposureScale || {};
    let xScale = es.dwelling && es.dwelling[settings.dwelling] !== undefined ? es.dwelling[settings.dwelling] : 1;
    for (const c of es.conditions || []) if (holds(c.if, settings, people)) xScale *= c.factor;
    // Work lost to illness or to dealing with a loss does not follow the
    // differences in death rates between places that the location factor
    // carries.
    const workScale = xScale;
    xScale *= cv(`${id}.scale`) !== undefined ? cv(`${id}.scale`) : (es.location && es.location[loc] !== undefined ? es.location[loc] : 1);
    const wd = h.workDays || null;
    // Where leaving is held up by roads, fuel and transport, time brings a
    // way out; where few can leave because there is nowhere better to go
    // (a nuclear war, a pandemic), it does not.
    const half = h.leave && h.leave.halfLifeDays !== undefined ? h.leave.halfLifeDays : (h.leave && h.leave.feasible >= 0.3 ? 10 : 0);
    // The exposures: the hazard's own, or those of each severity of its
    // profile.
    const xsrc = h.profile
      ? h.profile.severities.flatMap((sv, si) => (sv.exposures || []).map((src) => ({ src, si })))
      : (h.exposures || []).map((src) => ({ src, si: 0 }));
    // Where the household cannot leave, an item may open a way out (the
    // `openExit` effect): the day and the cost are then the item's.
    const exits = (!(h.leave && h.leave.feasible > 0) && exitsOf[id]) || null;
    // For some days after the event starts an hour of work is worth more
    // than usual. A reader's own multiplier replaces the data's.
    // The data give it for the hazard or, in a profile, for each scenario
    // (`response`): the worth of an hour while the response to the
    // catastrophe is being decided. Apart from that, a scenario may awaken
    // the public to the danger of AI (`awakens`, a chance); the hours of the
    // period after an awakening are worth `awakening.multiplier` times as
    // much, for `awakening.days`.
    const ownMult = settings.hourMultipliers && settings.hourMultipliers[id];
    const hazDays = h.multiplierDays > 0 ? h.multiplierDays : 0;
    const awk = m.awakening && m.awakening.days > 0 ? m.awakening : null;
    // A form may say itself what an hour is worth after an awakening it
    // causes (`awakened`). That figure takes in the response, so it replaces
    // the response multiplier instead of adding to it. The weeks at full
    // stretch last no longer than the general period.
    const own = h.awakened || null;
    const stretch = awk ? (own ? Math.min(own.days, awk.days) : awk.days) : 0;
    const responseOf = (sv) => {
      const r = sv && sv.response;
      const d = r ? (r.days > 0 ? r.days : 0) : hazDays;
      const x = d > 0 ? Math.max(0, typeof ownMult === 'number' ? ownMult : (r ? r.multiplier : (h.hourMultiplier === undefined ? 1 : h.hourMultiplier))) : 1;
      return [x, d];
    };
    const segsOf = (sv, awake) => {
      if (awake && own) return own.days > 0 && own.multiplier !== 1 ? [[own.multiplier - 1, own.days]] : [];
      const [x, d] = responseOf(sv);
      const out = [];
      if (d > 0 && x !== 1) out.push([x - 1, d]);
      if (awake) { if (awk.multiplier !== 1) out.push([awk.multiplier - 1, awk.days]); } else out.push(...NOSEG);
      return out;
    };
    const awakensOf = (sv) => (awk ? Math.max(0, Math.min(1, sv.awakens !== undefined ? sv.awakens : (h.awakens || 0))) : 0);
    // For the page: the response multiplier and its days, averaged over the
    // scenarios, and the chance that an occurrence awakens.
    let mult, multDays, awakens = 0;
    if (h.profile) {
      mult = 0; multDays = 0;
      for (const sv of h.profile.severities) { const [x, d] = responseOf(sv); mult += sv.share * x; multDays += sv.share * d; awakens += sv.share * awakensOf(sv); }
    } else { [mult, multDays] = responseOf(null); if (h.simple) awakens = awakensOf({}); }
    const hzSegs = segsOf(null, false);
    const exit0 = exits ? exits.reduce((a, b) => (b.fromDay < a.fromDay ? b : a)) : null;
    const hz = {
      id, index: hazards.length, p, per: form ? 'window' : 'year', count, spec: h,
      late: { staple: late.staple || 0, specialty: late.specialty || 0, none: 0 },
      feasible: h.leave ? h.leave.feasible : 0,
      earliest: exit0 ? exit0.fromDay || 0 : (h.leave ? h.leave.earliestDay : 0),
      leaveFixed: exit0 ? exit0.fixedUsdPerHousehold || 0 : (h.leave ? h.leave.fixedUsdPerHousehold : 0),
      leavePerDay: (exit0 ? (exit0.usdPerPersonDay || 0) : (h.leave ? h.leave.usdPerPersonDay : 0)) * nPeople,
      // The share of a worker's output lost on each day away from home.
      leaveWork: (h.leave && h.leave.workLossShare) || 0,
      mult, multDays, awakens,
      exit: !!exits,
      // The channels whose harm stops for a household that has left.
      exitEnds: exits ? new Set(exits.flatMap((x) => x.ends || []).filter((t) => t in channelIndex).map((t) => channelIndex[t])) : null,
      // Those who cannot leave at first find a way as time passes: the share
      // still stuck halves every `half` days.
      halfLife: half > 0 && isFinite(half) ? half : 0,
      scale: h.needScale || {},
      exposures: xsrc.map(({ src: x, si }, xi) => {
        const ch = (m.channels || {})[x.channel] || {};
        const mults = { ...(ch.multipliers || {}), ...(x.multipliers || {}) };
        const byL = x.micromortsPerPersonByLocation || {};
        let perPerson = byL[loc] !== undefined ? byL[loc] : (x.micromortsPerPerson || 0);
        // A country's own fallout figure is relative to the United States.
        if (x.channel === 'fallout' && cv(`${id}.falloutScale`) !== undefined) perPerson = (byL.us !== undefined ? byL.us : (x.micromortsPerPerson || 0)) * cv(`${id}.falloutScale`);
        // Lost work goes with the first exposure on the hazard's work
        // channel (in a profile, the first at each severity).
        const ownWork = x.workDaysLostPerPerson !== undefined || x.lastingCapacityLost !== undefined;
        // A profile may give the working days lost itself (`workDaysLostPerPerson`,
        // in full working days: `dayPerWorkDay` calendar days of the member's
        // hours each) and a lasting loss of capacity after the acute period.
        const work = ownWork ? workScale * (x.workDaysLostPerPerson || 0) * dayPerWorkDay
          : wd && wd.channel === x.channel && xsrc.findIndex((y) => y.si === si && y.src.channel === wd.channel) === xi ? workScale * (wd.days || 0) : 0;
        return {
          c: channelIndex[x.channel],
          mmBase: xScale * perPerson,
          mm: people.map((q) => multiplier(mults, q, 'mortality')),
          // Hardship and money lost are in the data and are not valued.
          work, ownWork,
          // The share of the member's capacity lost from the end of the
          // acute period to the end of the window.
          lasting: workScale * (x.lastingCapacityLost || 0),
          workOnMortality: x.channel === 'infection' || x.channel === 'seasonalInfection',
          // Days from the start of the event over which the harm accrues.
          overDays: x.overDays || 0,
        };
      }),
    };
    hazards.push(hz);
    let cold = settings.ticks && settings.ticks.coldWinters ? (h.coldShare || 0) : 0;
    let hot = settings.ticks && settings.ticks.hotSummers ? (h.hotShare || 0) : 0;
    if (cold + hot > 1) { const t = cold + hot; cold /= t; hot /= t; }
    const scale = (h.durationScale === undefined ? 1 : h.durationScale) * (cv(`${id}.durationFactor`) !== undefined ? cv(`${id}.durationFactor`) : 1);

    // What can happen in one occurrence: scenarios, each with a weight, a
    // severity quantile, the windows it opens and the exposures it brings.
    const scen = [];
    // Being forced out of the home, or having to live elsewhere for months,
    // is its own branch of each scenario: it may or may not happen however
    // severe the event, and when it does, what is stored at home is out of
    // reach for as long as it lasts.
    const branchDefs = [];
    if (h.profile) {
      // An event profile: at each severity, each consequence reaches a share
      // of households. The households a narrower consequence reaches are
      // taken to be among those a wider one reaches, so the shares cut the
      // households into nested groups.
      let cum = 0;
      // Households the form does not reach are awakened all the same, where
      // the chance of an occurrence is for the country as a whole.
      const reach = (h.pWindow || h.occurrences) && h.householdShare > 0 && h.householdShare < 1 ? h.householdShare : 1;
      h.profile.severities.forEach((sv, si) => {
        const q = cum + sv.share / 2;
        cum += sv.share;
        const entries = [];
        for (const [wid, w] of Object.entries(sv.windows || {})) entries.push({ hs: w.householdShare === undefined ? 1 : w.householdShare, wid, w });
        xsrc.forEach((x, n) => { if (x.si === si) entries.push({ hs: x.src.householdShare === undefined ? 1 : x.src.householdShare, x: n }); });
        const cuts = [...new Set(entries.map((t) => Math.min(1, t.hs)).filter((v) => v > 0))].sort((a, b) => a - b);
        const pa = awakensOf(sv);
        // The mix of scenarios may differ between window lengths.
        const first = scen.length;
        // Each group of households, awakened or not: an awakening raises
        // the worth of an hour and opens the period of full stretch.
        const variants = pa > 1e-9 ? [[pa, true], [1 - pa, false]] : [[1, false]];
        const branches = sv.branches || null;
        let prev = 0;
        for (const c of cuts) {
          const win = {}, xs = [], spells = [], wls = {};
          for (const t of entries) {
            if (Math.min(1, t.hs) < c) continue;
            if (t.wid) {
              win[t.wid] = scale * t.w.days;
              if (t.wid === 'water') win.shareTreatable = t.w.shareTreatable || 0;
              if (t.w.spells > 1) spells.push(t);
              if (t.w.workLossScale !== undefined && t.w.workLossScale !== 1) wls[t.wid] = Math.max(0, t.w.workLossScale);
            } else xs.push(t.x);
          }
          const levels = [...new Set(spells.map((t) => t.w.spells))].sort((a, b) => a - b);
          for (const [pw, awake] of variants) {
            if (!(pw > 1e-12)) continue;
            const segs = segsOf(sv, awake);
            const w0 = sv.share * (c - prev) * pw;
            scen.push({ w: w0, q, win: awake ? { ...win, fullStretch: awk.days } : win, xs, segs, branches, wls });
            // A window that recurs (`spells`): each further spell is an event
            // of its own with the windows that recur at least that often, the
            // household's reserve and stores refilled in between.
            let before = 1;
            for (const L of levels) {
              const again = {};
              for (const t of spells) if (t.w.spells >= L) { again[t.wid] = win[t.wid]; if (t.wid === 'water') again.shareTreatable = win.shareTreatable; }
              scen.push({ w: w0 * (L - before), q, win: again, xs: [], segs, branches: [], wls });
              before = L;
            }
          }
          prev = c;
        }
        // Awakened households that nothing else in the scenario reaches.
        const rest = (1 - prev) + (1 / reach - 1);
        if (pa > 1e-9 && rest > 1e-12) scen.push({ w: sv.share * rest * pa, q, win: { fullStretch: awk.days }, xs: [], segs: segsOf(sv, true), branches: [] });
        for (let i = first; i < scen.length; i++) scen[i].si = si;
        if (h.occurrences && sv.share > 0) {
          const mix = HZ.map((H) => { const t = occTotal(h, String(H)); return t > 0 ? (h.occurrences[String(H)][sv.id] || 0) / t / sv.share : 0; });
          for (let i = first; i < scen.length; i++) scen[i].mix = mix;
        }
      });
      // An awakening happens chiefly in the United States and opens the same
      // weeks everywhere. Elsewhere, the awakenings an occurrence there would
      // bring, beyond those of the reader's own country, count too.
      if (form && awk && h !== base && base.profile) {
        const of = (x, H) => {
          const key = String(H), hs = x.occurrences ? null : ((x.pWindow || {})[key] || 0);
          return x.profile.severities.reduce((a, sv) => a + (hs === null ? ((x.occurrences[key] || {})[sv.id] || 0) : hs * sv.share) * awakensOf(sv), 0);
        };
        const mix = HZ.map((H, n) => (count[n] > 0 ? Math.max(0, of(base, H) - of(h, H)) / count[n] : 0));
        if (mix.some((x) => x > 0)) scen.push({ w: 1, q: 0.5, win: { fullStretch: awk.days }, xs: [], segs: [[awk.multiplier - 1, awk.days]], branches: [], mix, si: 0 });
      }
      for (const b of h.profile.branches || []) branchDefs.push(b);
    } else {
      const allX = xsrc.map((_, n) => n);
      // A hazard that opens no window is one scenario, whatever its severity.
      const plain = !Object.keys(h.windows || {}).length;
      for (const [q, wq] of plain ? [[0.5, 1]] : quick ? QUICK.strata : STRATA) {
        const win = {};
        for (const [wid, w] of Object.entries(h.windows || {})) {
          if (wid === 'displacement') continue;
          const pOccur = w.pOccur;
          if (!(pOccur > 0) || q <= 1 - pOccur) continue;
          win[wid] = scale * windowDays(w.days, (q - (1 - pOccur)) / pOccur);
          if (wid === 'water') win.shareTreatable = w.shareTreatable || 0;
        }
        // A form given as plain windows may awaken the public, as a whole.
        const pa = h.simple ? awakensOf({}) * (own ? firstAwk : 1) : 0;
        if (pa > 1e-9) scen.push({ w: wq * pa, q, win: { ...win, fullStretch: stretch }, xs: allX, segs: segsOf(null, true) });
        scen.push({ w: wq * (1 - pa), q, win, xs: allX });
      }
      const dw = (h.windows || {}).displacement;
      if (dw) branchDefs.push({ window: 'displacement', pOccur: dw.pOccur, days: dw.days });
    }
    const branchesAt = (sc) => {
      let list = [[1, 0, 0]];
      for (const b of sc.branches || branchDefs) {
        const pb = Math.max(0, Math.min(1, b.pOccur));
        const d = scale * (typeof b.days === 'number' ? b.days : windowDays(b.days, sc.q));
        const next = [];
        for (const [pr, D, R] of list) {
          if (1 - pb > 1e-12) next.push([pr * (1 - pb), D, R]);
          if (pb > 1e-12) next.push(b.window === 'relocation' ? [pr * pb, D, d] : [pr * pb, d, R]);
        }
        list = next;
      }
      return list;
    };
    // Cold and heat matter only where power, gas or the heat itself is in
    // play.
    const inWeather = (x) => x.win.power > 0 || x.win.gas > 0 || x.win.heat !== undefined;
    const weather = scen.some(inWeather);
    const states = weather ? [['mild', 1 - cold - hot], ['cold', cold], ['hot', hot]] : [['mild', 1]];
    // An event is the same in a window of any length but for its chance,
    // for how much of it falls after the window's end, and for what a death
    // is worth (the work left before the window ends, from the days left
    // when the event starts: `remOf`), so the lengths share events: the
    // weight of each is summed over them, and a member's value of a
    // micromort is the average over them by weight. (The household's choice
    // of when to leave is then made on that average value.)
    const Tws = HZ.map((H) => (H === null ? Infinity : 365 * H));
    const yearsBy = HZ.map((H) => (H === null ? null : onsetYears(H, h.lastYearShare)));
    // The factor by which a scenario scales the work lost on an unmet day of
    // each need (`workLossScale` on the window that opens it), or null.
    let curWls = null;
    let curScen = 0;
    const push = (segs, bases, massOf, remOf, row, cookOut, powerOut, share, xs, xsc) => {
      let w = 0;
      const ws = bases.map((b, hI) => { const x = b > 0 ? b * massOf(hI) : 0; w += x; return x; });
      if (!(w > 0)) return;
      const pv = new Float64Array(nPeople), ph = new Float64Array(nPeople);
      let remAvg = 0;
      ws.forEach((x, hI) => {
        if (!(x > 0)) return;
        const rem = Math.max(0, remOf(hI));
        remAvg += x / w * rem;
        for (let t = 0; t < nPeople; t++) { const [usd, hr] = deathOf(t, rem, segs); pv[t] += 1e-6 * x / w * usd; ph[t] += 1e-6 * x / w * hr; }
      });
      ev.seg.push(segs); ev.rem.push(remAvg); ev.si.push(curScen);
      ev.hz.push(hz.index); ev.w.push(w); ev.pv.push(pv); ev.ph.push(ph); ev.gaps.push(row); ev.wls.push(curWls);
      ev.cookOut.push(cookOut); ev.powerOut.push(powerOut); ev.share.push(share);
      ev.xs.push(xs); ev.xsc.push(xsc);
    };
    for (const [state, wState] of states) {
      if (!(wState > 1e-9) && state !== states[0][0]) continue;
      let ws = wState;
      for (const sc of scen) {
        if (!(sc.w > 1e-12)) continue;
        // Elsewhere the three states are one event.
        if (weather && !inWeather(sc)) { if (state !== states[0][0]) continue; ws = 1; } else ws = wState;
        const g = deriveGaps(sc.win, state, settings);
        const segs = sc.segs || hzSegs;
        for (const [pBranch, D, R] of branchesAt(sc)) {
          const away = Math.max(D, R);
          const row = new Float64Array(K);
          curWls = null;
          curScen = sc.si || 0;
          if (sc.wls && Object.keys(sc.wls).length) {
            curWls = new Float64Array(K).fill(1);
            needs.forEach((n, k) => { const f = sc.wls[GAP_WINDOW[n.spec.gap] || n.spec.gap]; if (f !== undefined) curWls[k] = f; });
          }
          needs.forEach((n, k) => {
            if (n.count === 0) return;
            if (n.spec.gap === 'displacement') row[k] = D;
            else if (n.spec.gap === 'relocation') row[k] = R;
            else if (n.spec.gap === 'dataAccess') {
              // Own files and computer: out of reach on a share of the days
              // without internet, when an account is locked or a device
              // wiped, and for a while when the household is displaced.
              const A = n.spec.access || {};
              row[k] = Math.max(sc.win.dataAccess || 0, (A.commsShare || 0) * (g.comms || 0), Math.min(A.displacedCapDays || 0, (A.displacedShare || 0) * away));
            } else { const raw = g[n.spec.gap] || 0; row[k] = n.home ? Math.max(0, raw - away) : raw; }
          });
          const cookOut = Math.max(0, g.cookOut - away), powerOut = Math.max(0, g.power - away);
          const ones = sc.xs.map(() => 1);
          let longest = Math.max(cookOut, powerOut);
          for (let k = 0; k < K; k++) longest = Math.max(longest, row[k]);
          for (const n of sc.xs) longest = Math.max(longest, hz.exposures[n].overDays);
          // Unmet needs count only while the household is at home
          // (`homePresence`, applied in eventHarm); exposures count in full.
          const bases = HZ.map((H, hI) => HW[hI] * count[hI] * ws * sc.w * (sc.mix ? sc.mix[hI] : 1) * pBranch);
          let Tmin = Infinity, Tmax = 0;
          bases.forEach((b, hI) => { if (b > 0) { Tmin = Math.min(Tmin, Tws[hI]); Tmax = Math.max(Tmax, Tws[hI]); } });
          if (!(Tmax > 0)) continue;
          const whole = (hI) => (HZ[hI] === null ? NO_WINDOW_DAYS : onsetMean(yearsBy[hI], 0, Tws[hI]));
          if (longest <= (quick ? QUICK.minShare : ONSET_MIN_SHARE) * Tmin) { push(segs, bases, () => 1, whole, row, cookOut, powerOut, g.shareTreatable, sc.xs, ones); continue; }
          // Part of the event may fall after the end of the window: split
          // it by the days left when it starts.
          const span = Math.min(longest, Tmax);
          push(segs, bases, (hI) => (span < Tws[hI] ? onsetMass(yearsBy[hI], span, Tws[hI]) : 0), (hI) => onsetMean(yearsBy[hI], span, Tws[hI]), row, cookOut, powerOut, g.shareTreatable, sc.xs, ones);
          // The shorter the event against the window, the fewer parts.
          const parts = quick ? 1 : longest <= 0.1 * Tmin ? 1 : longest <= 0.4 * Tmin ? 2 : ONSET_SLICES;
          for (let i = 0; i < parts; i++) {
            const a = span * i / parts, b = span * (i + 1) / parts;
            const left = (a + b) / 2;
            push(segs, bases, (hI) => onsetMass(yearsBy[hI], a, b), () => left, row.map((v) => Math.min(v, left)), Math.min(cookOut, left), Math.min(powerOut, left), g.shareTreatable, sc.xs,
              sc.xs.map((n) => { const od = hz.exposures[n].overDays; return od > 0 ? Math.min(1, left / od) : 1; }));
          }
        }
      }
    }
  });
  const E = ev.hz.length;

  // Leave options per event.
  const Lopt = new Float64Array(E * J).fill(Infinity);
  const leaveCost = new Float64Array(E * J);
  // Days away from home under each leave option, which cost work.
  const leaveDays = new Float64Array(E * J);
  const allDv = people.reduce((a, q) => a + q.ownDv, 0), allHd = people.reduce((a, q) => a + q.ownHd, 0);
  // Options in use per event: "stay", then the leave days, which fill a prefix.
  const nOpt = new Uint8Array(E).fill(1);
  // Share of those unable to leave at first who are still stuck on each
  // leave day.
  const stuckBy = new Float64Array(E * J).fill(1);
  const active = [];
  for (let e = 0; e < E; e++) {
    const hz = hazards[ev.hz[e]];
    const row = ev.gaps[e];
    const act = [];
    let T = 0;
    for (let k = 0; k < K; k++) {
      if (row[k] > 0) { act.push(k); if (needs[k].leaveEnds) T = Math.max(T, row[k]); }
    }
    active.push(act);
    // Where an item opens the way out, leaving also ends the exposures the
    // destination ends, for the days they still had to run.
    if (hz.exit) ev.xs[e].forEach((n, q) => { const x = hz.exposures[n]; if (hz.exitEnds.has(x.c)) T = Math.max(T, x.overDays * ev.xsc[e][q]); });
    if (hz.feasible > 0 || hz.exit) {
      (quick ? QUICK.offsets : LEAVE_OFFSETS).forEach((off, i) => {
        const L = hz.earliest + off;
        if (L < T) {
          Lopt[e * J + i + 1] = L;
          leaveCost[e * J + i + 1] = hz.leaveFixed + hz.leavePerDay * (T - L);
          leaveDays[e * J + i + 1] = T - L;
          stuckBy[e * J + i + 1] = hz.halfLife ? Math.pow(0.5, off / hz.halfLife) : 1;
          nOpt[e] = i + 2;
        }
      });
    }
  }

  // ---- items ----
  const leaveFx = [];
  let review = null;
  const capProviders = {};
  const capFuel = {};
  const suppliers = needs.map(() => []);
  const needReducers = needs.map(() => []);
  const chanReducers = channelIds.map(() => []);
  const capNeeds = { cook: ['food'], campStove: ['food'], treatWater: ['water'] };

  // An item marked `perPerson` is offered once for each member it suits
  // (`perPersonWho`: only those with a stated condition), and each copy acts
  // on its owner alone. Its id is the item's id, "@", and the member's key.
  const specs = [];
  for (const it of m.items) {
    if (!it.perPerson) { specs.push({ it, person: undefined }); continue; }
    for (const p of people) if (!it.perPersonWho || (it.perPersonWho === 'worker' ? p.worker : p.flags[it.perPersonWho])) specs.push({ it, person: p.index });
  }
  const items = specs.map(({ it, person }, i) => {
    const owner = person === undefined ? null : people[person];
    const applicable = (it.conditions || []).every((c) => holds(c, settings, people));
    const ladder = it.ladder && it.ladder.length ? it.ladder : null;
    // Units are per person for items that scale with people: everyone, or
    // only those with a stated condition (the people on medication, say).
    const scale = owner ? 1 : it.scalesWith === 'person'
      ? Math.max(1, it.scalesWho ? people.filter((p) => p.flags[it.scalesWho]).length : nPeople)
      : 1;
    const life = it.lifeYears;
    const e = it.everydayShare || 0;
    // The cost of a dollar of purchase. Without a window, per year: spread
    // over the item's life, the everyday share costing only the return on
    // it. Over a window of H years: paid in full at the start and again each
    // time the item wears out inside the window, with nothing recovered at
    // its end; the everyday share costs the return on it for H years.
    const buys = (H, years) => Math.max(1, Math.ceil((years > 0 ? H / years : H) - 1e-9));
    const over = (f) => HZ.reduce((a, H, n) => a + HW[n] * f(H), 0);
    const capital = over((H) => (H === null ? (1 - e) * crf(rate, life) + e * rate : (1 - e) * buys(H, life) + e * rate * H));
    const setupFactor = over((H) => (H === null ? crf(rate, it.setupLifeYears || life) : buys(H, it.setupLifeYears || life)));
    // Cash is priced in dollars everywhere, and its cost is given whole as
    // upkeep, so it carries no price index and no charge for capital. An
    // item researched for each place carries that place's price.
    const placePrice = it.priceByPlace ? it.priceByPlace[loc] : undefined;
    const unitUsd = placePrice !== undefined ? placePrice : it.price * (it.capitalFree ? 1 : priceIndex);
    const perUnitCapital = it.capitalFree ? 0 : unitUsd * capital;
    // Money the item holds and the household still owns costs the return
    // forgone on it, each year: the amount times the gap between what it
    // would otherwise earn and what it earns where it is held, never below
    // zero.
    const tm = it.tiedUpMoney;
    const tiedUsd = tm ? tm.amountUsdPerUnit || 0 : 0;
    const gapOf = tm && tm.returnGap !== null && typeof tm.returnGap === 'object' ? (tm.returnGap[loc] !== undefined ? tm.returnGap[loc] : tm.returnGap.all) : (tm ? tm.returnGap : 0);
    const tiedCost = tiedUsd * Math.max(0, gapOf || 0);
    const perUnit = perUnitCapital + ((it.upkeepUsdPerUnitYear || 0) + (it.volumeLitres || 0) * storage + tiedCost) * meanYears;
    // A fixed price is paid once, with the first level (a heater, as against
    // the fuel that is the item's ladder), and once for all the members'
    // copies of a personal item (the kit for checking a mask's fit).
    const fixedHere = it.fixedPriceByPlace ? it.fixedPriceByPlace[loc] : undefined;
    const fixedUsd = fixedHere !== undefined ? fixedHere : (it.fixedPrice || 0) * priceIndex;
    // Time: setting up (spread over the item's life, or longer where the
    // set-up outlasts the stock), and upkeep. Charged per person where each
    // person must spend it; and, like money upkeep, cut by the everyday
    // share where the upkeep is itself everyday use. An hour is the owner's,
    // or for shared things that of the member whose hour is valued least.
    const hourUsd = (owner ? owner.hv : sharedHour) * prepShare * (it.hoursPerPerson ? scale : 1);
    const upkeepShare = it.everydayUpkeep ? 1 - e : 1;
    // The running cost in its three parts, for the item's details.
    const runningParts = {
      setupTime: (it.setupHours || 0) * setupFactor * hourUsd * upkeepShare,
      upkeepTime: (it.upkeepHoursPerYear || 0) * hourUsd * upkeepShare * meanYears,
      money: (it.upkeepUsdPerYear || 0) * upkeepShare * meanYears,
    };
    // Preparation that is itself the ladder (a plan of half a day or of two
    // days) is charged by the hour with each step.
    const unitHours = it.setupHoursPerUnit || 0;
    const perUnitSetup = unitHours * setupFactor * hourUsd * upkeepShare;
    const running = runningParts.setupTime + runningParts.upkeepTime + runningParts.money;
    const item = {
      i, id: owner ? `${it.id}@${owner.key}` : it.id, baseId: it.id, person, spec: it, applicable, ladder, scale,
      maxLevel: ladder ? ladder.length : 1,
      unitsAt: (level) => (level <= 0 ? 0 : (ladder ? ladder[Math.min(level, ladder.length) - 1].units : 1)),
      lateLevel: it.lateBuyLevel === undefined ? 1 : it.lateBuyLevel,
      // Of the households that could buy it late, the share that would.
      lateUptake: it.lateUptake === undefined ? 1 : it.lateUptake,
      reliability: it.reliability === undefined ? 1 : it.reliability,
      lateClass: it.lateBuyClass || 'none',
      requires: it.requires || [],
      unitUsd, perUnit, perUnitCapital, fixedCapital: fixedUsd * capital, running, runningParts, fixedUsd, tiedUsd, perUnitSetup,
      unitHours: unitHours * (it.hoursPerPerson ? scale : 1),
      siblings: [],
      // With costs by amount (`levels`), given for two people: the
      // part of them that falls on this item, and what an hour costs.
      share: owner ? 1 / 2 : it.scalesWith === 'person' ? scale / 2 : 1,
      hourUsd: (owner ? owner.hv : sharedHour) * prepShare,
      setupHours: (it.setupHours || 0) * (it.hoursPerPerson ? scale : 1),
      upkeepHours: (it.upkeepHoursPerYear || 0) * (it.hoursPerPerson ? scale : 1) * meanYears,
      leave: false,
      needSet: new Set(),
      chanSet: new Set(),
      sideRisks: [],
      annual: null,
    };
    if (!applicable) return item;
    for (const fx of it.effects || []) {
      if (fx.type === 'supply' && fx.capability) {
        // Fuel for a capability, in days: hours of stove burn, say, over the
        // hours a day the household uses.
        const perDay = fx.perPersonDay ? fx.perPersonDay * Math.max(1, nPeople) : (fx.perDay || 1);
        (capFuel[fx.capability] ||= []).push({ i, days: fx.amount / perDay });
        for (const nid of capNeeds[fx.capability] || []) if (nid in needIndex) item.needSet.add(needIndex[nid]);
      } else if (fx.type === 'supply') {
        const k = needIndex[fx.need];
        if (k === undefined || needs[k].count === 0) continue;
        if (owner) {
          // A member's own stock covers that member's days only.
          if (needs[k].slot[person] < 0) continue;
          suppliers[k].push({ i, days: fx.amount / needs[k].demandPer, pool: 'main', renew: !!fx.renewable, person });
          needs[k].personal = true;
        } else suppliers[k].push({ i, days: fx.amount * scale / needs[k].demand, pool: fx.pool || 'main', renew: !!fx.renewable, idle: fx.work === false });
        item.needSet.add(k);
      } else if (fx.type === 'capability') {
        (capProviders[fx.capability] ||= []).push(i);
        for (const nid of capNeeds[fx.capability] || []) if (nid in needIndex) item.needSet.add(needIndex[nid]);
      } else if (fx.type === 'reduce') {
        // `othersOnly`: the item protects everyone but the member who holds
        // it (someone trained in CPR cannot resuscitate themselves).
        const adj = fx.adherence === undefined ? 1 : fx.adherence;
        const red = {
          i, f: (fx.fraction || 0) * adj, on: fx.on || 'both', group: fx.group || null,
          person: owner ? person : undefined,
          work: !!fx.work,
          wr: typeof fx.workRatio === 'number' ? fx.workRatio : undefined,
          wrByLevel: fx.workRatioByLevel || null,
          exclude: fx.othersOnly ? holder : undefined,
          // A fraction that grows with the level owned (deeper stocks).
          byLevel: fx.fractionByLevel ? fx.fractionByLevel.map((x) => x * adj * (fx.levelScale === undefined ? 1 : fx.levelScale)) : null,
          hazards: !fx.hazards || fx.hazards.includes('all') ? null : new Set(fx.hazards),
          // Where the item works better in some kinds of occurrence than in
          // others: the fraction there, as a ratio to the general one.
          byScenario: null,
        };
        if (fx.fractionByScenario) {
          const general = fx.fractionByLevel ? Math.max(...fx.fractionByLevel) * (fx.levelScale === undefined ? 1 : fx.levelScale) : fx.fraction;
          if (general > 0) red.byScenario = Object.fromEntries(Object.entries(fx.fractionByScenario).map(([h, by]) => [h, Object.fromEntries(Object.entries(by).map(([s, f]) => [s, f / general]))]));
        }
        if (fx.othersOnly && people.length < 2) continue;
        if (fx.target in needIndex) {
          needReducers[needIndex[fx.target]].push(red);
          item.needSet.add(needIndex[fx.target]);
        } else if (fx.target in channelIndex) {
          chanReducers[channelIndex[fx.target]].push(red);
          item.chanSet.add(channelIndex[fx.target]);
        }
      } else if (fx.type === 'sideRisk') {
        const k = needIndex[fx.need];
        if (k !== undefined) item.sideRisks.push({ k, c: channelIndex[fx.channel], mm: fx.micromortsPerDay });
      } else if (fx.type === 'leave') {
        // Makes leaving likelier to be possible, or cheaper.
        leaveFx.push({
          i, feasible: fx.feasible || 0, cost: fx.cost || 0,
          hazards: !fx.hazards || fx.hazards.includes('all') ? null : new Set(fx.hazards),
        });
        item.leave = true;
      } else if (fx.type === 'openExit') {
        // Makes leaving possible where the household otherwise cannot. In
        // a hazard that can be left anyway it only makes leaving likelier.
        leaveFx.push({
          i, feasible: fx.feasible || 0, cost: 0, exit: true,
          hazards: !fx.hazards || fx.hazards.includes('all') ? null : new Set(fx.hazards),
        });
        item.leave = true;
      } else if (fx.type === 'annualRisk') {
        // A risk of owning the thing at all, every year (a firearm at home):
        // one figure for the owner, one for each other adult, one per child.
        // The owner is the holder (see above).
        const own = fx.micromortsOwner !== undefined ? fx.micromortsOwner : (fx.micromortsPerPersonYear || 0);
        const other = fx.micromortsOtherAdult !== undefined ? fx.micromortsOtherAdult : (fx.micromortsPerPersonYear || 0);
        const child = fx.micromortsChild !== undefined ? fx.micromortsChild : (fx.micromortsPerPersonYear || 0);
        const risk = people.map((p) => (p.index === holder ? own : p.age === 'child' ? child : other));
        // Over a window, every year of it.
        item.annual = {
          mm: risk.reduce((a, b) => a + b, 0) * meanYears,
          mmv: HZ.reduce((a, H, n) => a + HW[n] * yearsOf(H) * risk.reduce((b, r, j) => b + r * 1e-6 * deathOf(j, midRem(H), NOSEG)[0], 0), 0),
          hr: HZ.reduce((a, H, n) => a + HW[n] * yearsOf(H) * risk.reduce((b, r, j) => b + r * 1e-6 * deathOf(j, midRem(H), NOSEG)[1], 0), 0),
          usd: (fx.usdPerHouseholdYear || 0) * meanYears,
        };
      } else if (fx.type === 'review') {
        // Practice makes every other item likelier to work when needed.
        review = { i, factor: fx.failureFactor };
      }
    }
    return item;
  });
  // The members' copies of one personal item.
  for (const it of items) if (it.person !== undefined) it.siblings = items.filter((x) => x.baseId === it.baseId && x !== it).map((x) => x.i);
  // Copies for an earlier member who is alike in every way and has the same
  // things of their own: worth the same until one of the two is taken.
  const alike = people.map((p) => JSON.stringify([p.age, p.flags, p.hour, p.hoursYear]));
  for (const it of items) it.twins = it.person === undefined || it.person === holder ? [] : it.siblings.filter((s) => items[s].person < it.person && alike[items[s].person] === alike[it.person] && items[s].applicable);
  // An item that requires a capability is touched by whatever provides it.
  for (const it of items) {
    for (const cap of it.requires) {
      for (const p of capProviders[cap] || []) {
        for (const k of it.needSet) items[p].needSet.add(k);
        for (const c of it.chanSet) items[p].chanSet.add(c);
      }
    }
  }
  // Practice touches everything.
  if (review) {
    const it = items[review.i];
    needs.forEach((_, k) => it.needSet.add(k));
    channelIds.forEach((_, c) => it.chanSet.add(c));
  }
  // Whatever reduces a channel also reduces the side risks on that channel.
  for (const it of items) {
    for (const s of it.sideRisks) for (const r of chanReducers[s.c] || []) items[r.i].needSet.add(s.k);
  }
  const sideRiskOf = needs.map((_, k) => items.filter((it) => it.sideRisks.some((s) => s.k === k)));

  const eventsOfNeed = needs.map((_, k) => {
    const list = [];
    for (let e = 0; e < E; e++) if (ev.gaps[e][k] > 0) list.push(e);
    return list;
  });
  function eventsOf(needSet) {
    if (needSet.size === 1) return eventsOfNeed[[...needSet][0]];
    const seen = new Uint8Array(E);
    const list = [];
    for (const k of needSet) for (const e of eventsOfNeed[k]) if (!seen[e]) { seen[e] = 1; list.push(e); }
    return list;
  }
  const leaveEvents = [];
  for (let e = 0; e < E; e++) if (nOpt[e] > 1) leaveEvents.push(e);
  // The events in which something is exposed on each channel.
  const eventsOfChan = channelIds.map((_, c) => {
    const list = [];
    for (let e = 0; e < E; e++) if (ev.xs[e].some((n) => hazards[ev.hz[e]].exposures[n].c === c)) list.push(e);
    return list;
  });
  // The events an addition can change: those in which one of its needs is
  // unmet, those with an exposure on one of its channels, and, if it bears
  // on leaving, those in which leaving is an option.
  function eventsFor(needSet, leave, chanSet) {
    const list = eventsOf(needSet);
    if (!leave && !chanSet.size) return list;
    const seen = new Uint8Array(E);
    const out = [];
    for (const e of list) { seen[e] = 1; out.push(e); }
    for (const c of chanSet) for (const e of eventsOfChan[c]) if (!seen[e]) { seen[e] = 1; out.push(e); }
    if (leave) for (const e of leaveEvents) if (!seen[e]) out.push(e);
    return out;
  }
  for (const it of items) it.events = eventsFor(it.needSet, it.leave, it.chanSet);

  // ---- what the household has, in expectation ----
  //
  // An owned item works with its reliability. Whether owned or not, a
  // household with warning may buy it late: the hazard says how likely the
  // shops still have it, the item how likely a household is to think of it.
  // Buying late what one already owns adds nothing.
  // These depend on the kit and the hazard, not on the event, and are asked
  // for thousands of times; they are kept until the kit changes.
  let version = 1;
  const nH = hazards.length;
  const memo = (size) => ({ v: new Float64Array(size), s: new Int32Array(size) });
  const unitsMemo = memo(items.length * nH), haveMemo = memo(items.length * nH), worksMemo = memo(items.length * nH);
  const personalList = (list) => list.some((r) => r.person !== undefined || r.exclude !== undefined);
  needReducers.forEach((list, k) => { list.id = k; list.personal = personalList(list); });
  chanReducers.forEach((list, c) => { list.id = K + c; list.personal = personalList(list); });
  const EMPTY = [];
  // Shares of a harm that remain after the items acting on it: for each list
  // of reducers, kind of harm and hazard, one per member and, last, one for
  // the household as a whole (money, which no member's own item touches).
  // keepOf returns where they start in KV; the final block is all ones.
  // Kinds of harm a reducer may act on: hardship, mortality, and lost work.
  // Lost work falls only with items that let a member work (`work: true`):
  // a radio eases a day without news but does not restore the internet.
  // `xwork`: the working days lost through a channel, which fall with the
  // deaths unless the item gives its own share for them (`workRatio`).
  const KINDS = { hardship: 0, mortality: 1, work: 2, xwork: 3 };
  // One slot for each hazard, and one for each scenario of those in which
  // some effect differs by scenario.
  let nSlots = 0;
  const split = new Set([...needReducers, ...chanReducers].flat().flatMap((r) => Object.keys(r.byScenario || {})));
  for (const hz of hazards) {
    hz.slot = nSlots;
    hz.scenarioIds = split.has(hz.id) && hz.spec.profile ? hz.spec.profile.severities.map((s) => s.id) : null;
    nSlots += hz.scenarioIds ? hz.scenarioIds.length : 1;
  }
  // The scenario of the event being worked out.
  let curSi = 0;
  const nKeep = (K + channelIds.length) * 4 * nSlots;
  const KV = new Float64Array((nKeep + 1) * NP1);
  const ONE = nKeep * NP1;
  KV.fill(1, ONE);
  const keepStamp = new Int32Array(nKeep);
  // The shares kept change only where an item of the list, or one that makes
  // such an item work, has changed: each list has the version of its last
  // change (`bump`).
  const listVersion = new Int32Array(K + channelIds.length).fill(1);
  const allLists = [...needReducers, ...chanReducers];
  for (const it of items) {
    const acts = (i) => i === it.i || items[i].requires.some((cap) => (capProviders[cap] || []).includes(it.i));
    it.lists = review && review.i === it.i ? allLists.map((l) => l.id) : allLists.filter((l) => l.some((x) => acts(x.i))).map((l) => l.id);
  }
  function bump(add) {
    version++;
    if (add) { for (const [i] of add) for (const id of items[i].lists) listVersion[id] = version; } else listVersion.fill(version);
  }
  function reliabilityOf(it, level) {
    if (level[it.i] <= 0) return 0;
    if (review && review.i !== it.i && !it.spec.noReview && level[review.i] > 0) {
      const works = items[review.i].reliability;
      return 1 - (1 - it.reliability) * (1 - works * (1 - review.factor));
    }
    return it.reliability;
  }
  const lateP = (it, hz) => (it.applicable ? hz.late[it.lateClass] * it.lateUptake : 0);
  function pHave(it, level, hz) {
    const key = it.i * nH + hz.index;
    if (haveMemo.s[key] === version) return haveMemo.v[key];
    const r = reliabilityOf(it, level), pl = lateP(it, hz);
    haveMemo.s[key] = version;
    return (haveMemo.v[key] = r + (1 - r) * pl);
  }
  function unitsIn(it, level, hz) {
    const key = it.i * nH + hz.index;
    if (unitsMemo.s[key] === version) return unitsMemo.v[key];
    const r = reliabilityOf(it, level), pl = lateP(it, hz);
    const uo = it.unitsAt(level[it.i]), ul = it.unitsAt(it.lateLevel);
    unitsMemo.s[key] = version;
    return (unitsMemo.v[key] = r * (pl * Math.max(uo, ul) + (1 - pl) * uo) + (1 - r) * pl * ul);
  }
  function pCap(cap, level, hz) {
    let none = 1;
    for (const i of capProviders[cap] || []) none *= 1 - pHave(items[i], level, hz);
    return 1 - none;
  }
  function pWorks(it, level, hz) {
    if (!it.requires.length) return 1;
    const key = it.i * nH + hz.index;
    if (worksMemo.s[key] === version) return worksMemo.v[key];
    let p = 1;
    for (const cap of it.requires) p *= pCap(cap, level, hz);
    worksMemo.s[key] = version;
    return (worksMemo.v[key] = p);
  }
  const fractionAt = (r, lv) => (r.byLevel ? (lv > 0 ? r.byLevel[Math.min(lv, r.byLevel.length) - 1] : 0) : r.f);
  // Expected share of a harm that remains for member t (or, with t = -1, for
  // the household as a whole) after the items acting on it.
  // The part of a list that is owned or may be had late.
  function inPlay(list, level) {
    if (list.seen !== listVersion[list.id]) {
      list.seen = listVersion[list.id];
      list.now = list.filter((r) => items[r.i].applicable && (level[r.i] > 0 || items[r.i].lateClass !== 'none'));
    }
    return list.now;
  }
  function keepOne(list, level, kind, hz, t) {
    let keep = 1;
    let groups = null;
    for (const r of inPlay(list, level)) {
      if (kind === 'xwork' ? r.on !== 'both' && r.on !== 'mortality' : kind === 'work' ? !r.work : r.on !== 'both' && r.on !== kind) continue;
      if (r.hazards && !r.hazards.has(hz.id)) continue;
      if (r.person !== undefined && r.person !== t) continue;
      if (r.exclude !== undefined && r.exclude === t) continue;
      const it = items[r.i];
      if (!it.applicable) continue;
      const rel = reliabilityOf(it, level), pl = lateP(it, hz);
      const have = (rel + (1 - rel) * pl) * pWorks(it, level, hz);
      if (have <= 0) continue;
      let fo = fractionAt(r, level[it.i]), fl = fractionAt(r, it.lateLevel);
      const by = r.byScenario && hz.scenarioIds ? r.byScenario[hz.id] : undefined;
      const ratio = by ? by[hz.scenarioIds[curSi]] : undefined;
      if (ratio !== undefined) { fo = Math.min(1, fo * ratio); fl = Math.min(1, fl * ratio); }
      const wr = r.wrByLevel ? r.wrByLevel[Math.max(1, Math.min(level[it.i], r.wrByLevel.length)) - 1] : r.wr;
      let removed = (rel * (pl * Math.max(fo, fl) + (1 - pl) * fo) + (1 - rel) * pl * fl) * pWorks(it, level, hz);
      if (kind === 'xwork' && wr !== undefined) removed = Math.min(have, removed * wr);
      if (r.group) { groups ||= {}; (groups[r.group] ||= []).push([removed / have, have]); } else keep *= 1 - removed;
    }
    if (groups) {
      for (const g of Object.values(groups)) {
        // Within a group only the best item present counts.
        g.sort((a, b) => b[0] - a[0]);
        let none = 1, removed = 0;
        for (const [f, have] of g) { removed += none * have * f; none *= 1 - have; }
        keep *= 1 - removed;
      }
    }
    return keep;
  }
  function keepOf(list, level, kind, hz) {
    if (!list || !list.length) return ONE;
    const key = (list.id * 4 + KINDS[kind]) * nSlots + hz.slot + (hz.scenarioIds ? curSi : 0);
    const base = key * NP1;
    if (keepStamp[key] >= listVersion[list.id]) return base;
    keepStamp[key] = version;
    if (!list.personal) { const v = keepOne(list, level, kind, hz, -1); for (let t = 0; t < NP1; t++) KV[base + t] = v; }
    else for (let t = 0; t < NP1; t++) KV[base + t] = keepOne(list, level, kind, hz, t === nPeople ? -1 : t);
    return base;
  }

  // Food. A household with F days of full rations facing a window of W days
  // does not eat normally and then starve: it stretches what it has. The
  // plan that costs fewer productive hours (by death and by lost work, at the
  // members' hour values) is taken: eat in full and then go without, or
  // ration (half rations while that lasts the window; else quarter rations;
  // else quarter rations and then nothing). Returns dollars per person, two
  // mortality sums (`a`, to which each person's multiplier applies in full,
  // and `b`, the part of a long fast on which age adds less), and the days
  // without food, which cost work.
  const plan = { usd: 0, a: 0, b: 0, fast: 0 };
  function foodPlan(n, W, F) {
    const spec = n.spec;
    const fast = (d, out) => {
      if (d <= 0) return;
      const all = cumulative(spec.mortality.steps, d), early = cumulative(spec.mortality.steps, Math.min(d, 30));
      out.usd += cumulative(spec.hardship.steps, d); out.a += early; out.b += all - early; out.fast += d;
    };
    const part = (curve, d, out) => {
      if (d <= 0) return;
      out.usd += cumulative(curve.hardship.steps, d); out.a += cumulative(curve.mortality.steps, d);
      // A day on short rations costs a share of the work a day without food
      // costs (`workShare`), counted as that share of such a day.
      out.fast += d * (curve.workShare || 0);
    };
    const p1 = { usd: 0, a: 0, b: 0, fast: 0 };
    fast(W - F, p1);
    const R = spec.rationing;
    let best = p1;
    if (R && F > 0) {
      const p2 = { usd: 0, a: 0, b: 0, fast: 0 };
      if (W <= 2 * F) part(R.half, 2 * (W - F), p2);
      else if (W <= 4 * F) { part(R.half, 4 * F - W, p2); part(R.quarter, 2 * W - 4 * F, p2); }
      else { part(R.quarter, 4 * F, p2); fast(W - 4 * F, p2); }
      const cost = (p) => p.usd * n.H + p.a * n.VX + p.b * n.VXcap + p.fast * n.D;
      if (cost(p2) < cost(p1)) best = p2;
    }
    plan.usd = best.usd; plan.a = best.a; plan.b = best.b; plan.fast = best.fast;
    return plan;
  }

  // `steps`: the need's loss by unmet day, where it changes in a long
  // spell; the share is then the average over the unmet days.
  // `wScale`: the scenario's own factor on the loss (`workLossScale`); the
  // scaled loss is never more than a whole day.
  let wScale = 1;
  function workRow(wb, j, x, U, f, steps) {
    if (x.w > 0 && U > 0) { const o = wb + j * nPeople + x.i; scrU[o] = U; scrW[o] = Math.min(1, (steps ? cumulative(steps, U) / U : x.w) * wScale) * f; }
  }
  // Harm on need k in event e, for each leave option: dollars (hardship),
  // and for each member the micromorts, not yet capped at certainty: a
  // member's risks from every need and exposure of one event are added up
  // and capped together in eventHarm, so that nobody dies more than once.
  const own = new Float64Array(Math.max(1, nPeople));
  function needRow(e, k, level, out$, outP, wb) {
    const n = needs[k];
    const spec = n.spec;
    const hz = hazards[ev.hz[e]];
    const g = ev.gaps[e][k];
    wScale = ev.wls[e] ? ev.wls[e][k] : 1;
    curSi = ev.si[e];
    const mem = n.members;
    const nm = mem.length;
    let stock = 0, cookStock = 0, renew = 0, stockIdle = 0;
    if (n.personal) own.fill(0);
    for (const s of suppliers[k]) {
      const it = items[s.i];
      const u = unitsIn(it, level, hz) * pWorks(it, level, hz);
      if (u <= 0) continue;
      if (s.person !== undefined) own[n.slot[s.person]] += u * s.days;
      else if (s.renew) renew += u * s.days;
      else if (s.pool === 'cook') cookStock += u * s.days;
      else { stock += u * s.days; if (s.idle) stockIdle += u * s.days; }
    }
    const food = spec.special === 'food';
    let fuelDays = 0, ready = 0, cookBase = 0, cookOut = 0, pTreat = 0;
    if (food) {
      for (const f of capFuel.cook || []) {
        const it = items[f.i];
        fuelDays += unitsIn(it, level, hz) * pWorks(it, level, hz) * f.days;
      }
      // The kitchen: part ready to eat, part needing a cooker, part chilled
      // (lost in a power cut of five days or more). After a while without a
      // cooker a household improvises one.
      const B = n.baseline;
      const chilled = spec.chilledShare || 0, cookShare = spec.cookShare || 0;
      ready = B * (1 - chilled - cookShare) + (ev.powerOut[e] < 5 ? B * chilled : 0);
      cookBase = B * cookShare;
      const improvise = spec.improviseCookDays ? (spec.improviseCookDays[settings.dwelling] || Infinity) : Infinity;
      cookOut = Math.min(ev.cookOut[e], improvise);
    } else if (spec.special === 'water') {
      pTreat = pCap('treatWater', level, hz);
    }
    const sc = hz.scale[n.id] || NO_SCALE;
    const scH = sc.hardship === undefined ? 1 : sc.hardship;
    const scM = sc.mortality === undefined ? 1 : sc.mortality;
    const bH = n.H > 0 ? keepOf(needReducers[k], level, 'hardship', hz) : ONE;
    const bM = n.deadly ? keepOf(needReducers[k], level, 'mortality', hz) : ONE;
    const bW = keepOf(needReducers[k], level, 'work', hz);
    // Hardship and lost work per unmet day, with each member's share kept.
    let HK = 0;
    for (const x of mem) HK += x.h * KV[bH + x.i];
    // Lost work: for each option and member, the days unmet and the share of
    // a day's work each costs, combined across needs in eventHarm.
    // (Short loops: `fill` is slow on a few elements.)
    if (anyWork) for (let q = wb, end = wb + nOpt[e] * nPeople; q < end; q++) { scrU[q] = 0; scrW[q] = 0; }
    const risky = sideRiskOf[k];
    const cap = spec.lateMultiplierCap;
    const nj = nOpt[e];
    for (let j = 0; j < nj; j++) {
      const L = Lopt[e * J + j];
      const gL = n.leaveEnds ? Math.min(g, L) : g;
      let usd = 0;
      const o = j * nPeople;
      // Leaving changes nothing here: the same as staying (the first option).
      if (j > 0 && gL === g) {
        for (let t = 0; t < nPeople; t++) outP[o + t] = outP[t];
        if (anyWork) for (let t = 0; t < nPeople; t++) { scrU[wb + o + t] = scrU[wb + t]; scrW[wb + o + t] = scrW[wb + t]; }
        out$[j] = out$[0];
        continue;
      }
      for (let t = 0; t < nPeople; t++) outP[o + t] = 0;
      if (food) {
        const cookable = Math.max(0, gL - cookOut) + fuelDays;
        const F = ready + stock + Math.min(cookBase + cookStock, cookable);
        if (gL > F) {
          const p = foodPlan(n, gL, F);
          usd = p.usd * HK * scH;
          if (anyWork) for (const x of mem) workRow(wb, j, x, p.fast, KV[bW + x.i] * scH, n.wSteps);
          for (const x of mem) outP[o + x.i] += (p.a * x.x + p.b * (cap ? Math.min(x.x, cap) : x.x)) * KV[bM + x.i] * scM;
        }
      } else {
        let untreated = 1;
        if (spec.special === 'water' && ev.share[e] > 0) {
          // Where unsafe water can still be had, treating it ends the harm:
          // with a filter or tablets, or by boiling on the days the cooker
          // works.
          const boil = gL > 0 ? Math.max(0, gL - ev.cookOut[e]) / gL : 0;
          untreated = 1 - ev.share[e] * (pTreat + (1 - pTreat) * boil);
        }
        const short = gL * (1 - Math.min(1, renew)) - n.baseline - stock;
        if (!n.personal) {
          const U = Math.max(0, short);
          // A supply that does not restore work (`work: false`) leaves the
          // day unmet as far as work goes.
          const UW = stockIdle > 0 ? Math.max(0, short + stockIdle) : U;
          if (anyWork && UW > 0) for (const x of mem) workRow(wb, j, x, UW, KV[bW + x.i] * scH * untreated, n.wSteps);
          if (U > 0) {
            usd = cumulative(spec.hardship.steps, U) * HK * scH * untreated;
            const cM = cumulative(spec.mortality.steps, U) * scM * untreated;
            if (cM > 0) for (const x of mem) outP[o + x.i] += cM * x.x * KV[bM + x.i];
          }
        } else {
          // Members with stocks of their own run short on different days.
          for (let q = 0; q < nm; q++) {
            const x = mem[q];
            const U = Math.max(0, short - own[q]);
            if (U <= 0) continue;
            usd += cumulative(spec.hardship.steps, U) * x.h * KV[bH + x.i] * scH * untreated;
            if (anyWork) workRow(wb, j, x, U, KV[bW + x.i] * scH * untreated, n.wSteps);
            outP[o + x.i] += cumulative(spec.mortality.steps, U) * x.x * KV[bM + x.i] * scM * untreated;
          }
        }
      }
      for (const it of risky) {
        const have = pHave(it, level, hz);
        if (have <= 0) continue;
        for (const s of it.sideRisks) {
          if (s.k !== k) continue;
          const sup = suppliers[k].find((x) => x.i === it.i);
          const used = Math.min(Math.max(0, gL - n.baseline), sup ? unitsIn(it, level, hz) * sup.days : Infinity);
          const r = s.mm * used * have * KV[keepOf(chanReducers[s.c], level, 'mortality', hz) + nPeople];
          for (const x of mem) outP[o + x.i] += r;
        }
      }
      out$[j] = usd;
    }
  }

  // ---- state for the current kit ----
  // Per event, need and option: dollars, and each member's micromorts.
  const NPJ = J * nPeople;
  // Rows are kept only for the needs unmet in an event and the options it
  // has, side by side: `rowAt` says where each starts.
  const rowAt = new Int32Array(E * K).fill(-1);
  let nRows = 0;
  for (let e = 0; e < E; e++) for (const k of active[e]) { rowAt[e * K + k] = nRows; nRows += nOpt[e]; }
  const R$ = new Float64Array(nRows);
  const RP = new Float64Array(nRows * nPeople);
  // Totals over needs, per event and leave option.
  const S$ = new Float64Array(E * J);
  const SP = new Float64Array(E * NPJ);
  const cur$ = new Float64Array(E);
  const curM = new Float64Array(E);
  const curV = new Float64Array(E);
  // Productive hours lost, per event (not raised by any multiplier).
  const curH = new Float64Array(E);
  const totH = new Float64Array(J), oH = new Float64Array(J);
  const tmp$ = new Float64Array(J), tmpP = new Float64Array(Math.max(1, NPJ));
  const tot$ = new Float64Array(J), totP = new Float64Array(Math.max(1, NPJ));
  // Per option, with the event's exposures added: dollars, micromorts and
  // valued micromorts.
  const o$ = new Float64Array(J), oM = new Float64Array(J), oV = new Float64Array(J);
  const xP = new Float64Array(Math.max(1, nPeople));
  // A risk of death as micromorts that add up: −ln(1 − p), in millionths.
  const addable = (r) => (r <= 0 ? 0 : -1e6 * Math.log1p(-Math.min(r, 1e6 - 1e-6) / 1e6));
  const res = { usd: 0, mm: 0, mmv: 0, hr: 0 };
  // Lost work, kept per row (event, need), option and member: unmet days and
  // the share of a day's work each costs. Only households with a member
  // valued for their work need it.
  const anyWork = people.some((p) => p.dv > 0);
  const RU = anyWork ? new Float32Array(nRows * nPeople) : null;
  const RW = anyWork ? new Float32Array(nRows * nPeople) : null;
  const scrU = new Float32Array(K * J * nPeople), scrW = new Float32Array(K * J * nPeople);
  const fromScr = new Uint8Array(K);
  const pairU = new Float64Array(K), pairW = new Float64Array(K);
  // Lost work in dollars for option j: for each member, the needs unmet are
  // taken to overlap as much as they can (all from the first unmet day), and
  // on a day when several are unmet the shares combine as 1 − Π(1 − share),
  // so that no day costs more than a day's work.
  const workNeeds = needs.map((n) => n.members.some((x) => x.w > 0));
  const activeWork = anyWork ? active.map((list) => list.filter((k) => workNeeds[k])) : null;
  // Members who belong to the same needs, with no item of their own that
  // restores work, lose the same days; each group is worked out once.
  const personalWork = needReducers.some((list) => list.some((r) => r.work && r.person !== undefined));
  const workGroups = [];
  for (const p of people) {
    if (!(p.dv > 0)) continue;
    const sig = needs.map((n) => (n.slot[p.index] >= 0 ? n.members[n.slot[p.index]].w : -1)).join();
    const g = !personalWork && workGroups.find((x) => x.sig === sig);
    if (g) { g.dv += p.dv; g.hd += p.hd; } else workGroups.push({ sig, p, dv: p.dv, hd: p.hd });
  }
  // Also sets `workHr`, the hours lost. Unmet days are counted from the
  // start of the event, and those inside the hazard's period of higher value
  // are raised by its multiplier, in dollars only.
  let workHr = 0;
  function workCost(e, j) {
    let usd = 0, hr = 0;
    const segs = ev.seg[e];
    const list = activeWork[e];
    const nSegs = segs.length, nList = list.length;
    let days = 0, raised = 0, last = -1;
    for (let q = 0; q < workGroups.length; q++) {
      const grp = workGroups[q], me = grp.p.index;
      // The same days as the member before: the same loss.
      let same = last >= 0;
      for (let i = 0; same && i < nList; i++) {
        const k = list[i];
        if (fromScr[k]) { const o = (k * J + j) * nPeople; same = scrU[o + me] === scrU[o + last] && scrW[o + me] === scrW[o + last]; } else { const o = (rowAt[e * K + k] + j) * nPeople; same = RU[o + me] === RU[o + last] && RW[o + me] === RW[o + last]; }
      }
      last = me;
      if (!same) {
        let n = 0;
        for (let i = 0; i < nList; i++) {
          const k = list[i];
          let u, w;
          if (fromScr[k]) { const o = (k * J + j) * nPeople + me; u = scrU[o]; w = scrW[o]; } else { const o = (rowAt[e * K + k] + j) * nPeople + me; u = RU[o]; w = RW[o]; }
          if (!(u > 0 && w > 0)) continue;
          // Insertion in order of unmet days, longest first.
          let m = n++;
          while (m > 0 && pairU[m - 1] < u) { pairU[m] = pairU[m - 1]; pairW[m] = pairW[m - 1]; m--; }
          pairU[m] = u; pairW[m] = w < 1 ? w : 1;
        }
        let keep = 1;
        days = 0; raised = 0;
        for (let m = 0; m < n; m++) {
          keep *= 1 - pairW[m];
          const hi = pairU[m], lo = m + 1 < n ? pairU[m + 1] : 0;
          if (hi === lo) continue;
          days += (hi - lo) * (1 - keep);
          for (let s = 0; s < nSegs; s++) { const D = segs[s][1]; raised += segs[s][0] * ((hi < D ? hi : D) - (lo < D ? lo : D)) * (1 - keep); }
        }
      }
      usd += (days + raised) * grp.dv;
      hr += days * grp.hd;
    }
    workHr = hr;
    return usd;
  }
  function workChanged(e, fresh, j) {
    for (const k of fresh) {
      if (!workNeeds[k] || !(ev.gaps[e][k] > 0)) continue;
      const a = (k * J + j) * nPeople, b = (rowAt[e * K + k] + j) * nPeople;
      for (let t = 0; t < nPeople; t++) if (scrU[a + t] !== RU[b + t] || scrW[a + t] !== RW[b + t]) return true;
    }
    return false;
  }
  // Lost work per event and option for the current kit.
  const SW = anyWork ? new Float64Array(E * J) : null;
  const SWH = anyWork ? new Float64Array(E * J) : null;
  const storeWork = (e, k) => {
    const from = k * J * nPeople, to = rowAt[e * K + k] * nPeople, len = nOpt[e] * nPeople;
    for (let q = 0; q < len; q++) { RU[to + q] = scrU[from + q]; RW[to + q] = scrW[from + q]; }
  };

  // The exposures of event e under a kit, for a household that leaves on day
  // L (Infinity: stays): dollars, returned, and each member's micromorts,
  // into xP.
  let xHr = 0;
  function expose(e, hz, level, L) {
    const xs = ev.xs[e], xsc = ev.xsc[e];
    curSi = ev.si[e];
    let xUsd = 0;
    xHr = 0;
    xP.fill(0);
    for (let n = 0; n < xs.length; n++) {
      const x = hz.exposures[xs[n]];
      let sc = xsc[n];
      if (L < Infinity && hz.exitEnds.has(x.c)) { const od = x.overDays * sc; sc = od > 0 ? sc * Math.min(1, L / od) : sc; }
      const list = chanReducers[x.c] || EMPTY;
      if (x.work || x.lasting) {
        const b = keepOf(list, level, x.ownWork ? 'xwork' : x.workOnMortality ? 'mortality' : 'hardship', hz);
        let usd = 0, hr = 0;
        for (const p of people) { usd += p.dv * KV[b + p.index]; hr += p.hd * KV[b + p.index]; }
        // The lost work days are raised, in dollars, for the share of them
        // that falls in a period of higher value.
        let raise = 1;
        for (const [ex, D] of ev.seg[e]) raise += ex * (x.overDays > 0 ? Math.min(1, D / x.overDays) : 1);
        // The lasting loss runs from the end of the acute period to the end
        // of the window.
        const after = x.lasting ? x.lasting * Math.max(0, ev.rem[e] - x.overDays) : 0;
        let raiseAfter = 1;
        for (const [ex, D] of ev.seg[e]) if (D === Infinity) raiseAfter += ex;
        xUsd += usd * (x.work * raise * sc + after * raiseAfter);
        xHr += hr * (x.work * sc + after);
      }
      if (x.mmBase) {
        const bM = keepOf(list, level, 'mortality', hz);
        for (let t = 0; t < nPeople; t++) xP[t] += addable(saturate(x.mmBase * x.mm[t]) * KV[bM + t] * sc);
      }
    }
    return xUsd;
  }

  // Harm in event e. Needs in `fresh` are recomputed for `level`; the rest
  // come from the cache. With `store`, recomputed rows replace the cache.
  // With `needsOnly`, the kit differs from the stored one only in items that
  // act on needs: where no row changes, nothing does, and null is returned.
  function eventHarm(e, fresh, level, store, needsOnly = false) {
    const nj = nOpt[e];
    let moved = !needsOnly;
    const sb = e * J, pb = sb * nPeople, np = nj * nPeople;
    if (anyWork) fromScr.fill(0);
    if (fresh === null) {
      for (let j = 0; j < nj; j++) tot$[j] = 0;
      totP.fill(0, 0, np);
      for (const k of active[e]) {
        const base = rowAt[e * K + k];
        needRow(e, k, level, tmp$, tmpP, k * J * nPeople);
        if (anyWork) { fromScr[k] = 1; if (store) storeWork(e, k); }
        for (let j = 0; j < nj; j++) { tot$[j] += tmp$[j]; R$[base + j] = tmp$[j]; }
        for (let q = 0; q < np; q++) { totP[q] += tmpP[q]; RP[base * nPeople + q] = tmpP[q]; }
      }
      for (let j = 0; j < nj; j++) S$[sb + j] = tot$[j];
      for (let q = 0; q < np; q++) SP[pb + q] = totP[q];
    } else {
      // Start from the stored totals and swap in the rows that changed.
      for (let j = 0; j < nj; j++) tot$[j] = S$[sb + j];
      for (let q = 0; q < np; q++) totP[q] = SP[pb + q];
      const row = ev.gaps[e];
      for (const k of fresh) {
        if (!(row[k] > 0)) continue;
        const base = rowAt[e * K + k];
        needRow(e, k, level, tmp$, tmpP, k * J * nPeople);
        if (anyWork) { fromScr[k] = 1; if (store) storeWork(e, k); }
        for (let j = 0; j < nj; j++) {
          if (tmp$[j] === R$[base + j]) continue;
          moved = true;
          tot$[j] += tmp$[j] - R$[base + j];
          if (store) R$[base + j] = tmp$[j];
        }
        for (let q = 0; q < np; q++) {
          if (tmpP[q] === RP[base * nPeople + q]) continue;
          moved = true;
          totP[q] += tmpP[q] - RP[base * nPeople + q];
          if (store) RP[base * nPeople + q] = tmpP[q];
        }
      }
      if (!moved && anyWork) for (let j = 0; j < nj && !moved; j++) moved = workChanged(e, fresh, j);
      if (!moved) return null;
      if (store) {
        for (let j = 0; j < nj; j++) S$[sb + j] = tot$[j];
        for (let q = 0; q < np; q++) SP[pb + q] = totP[q];
      }
    }
    // Lost work is not additive across needs, so it is worked out afresh
    // from the rows each time; the stored totals leave it out.
    if (anyWork) {
      // Recomputed only for the options in which a recomputed row's lost
      // work differs from the stored one.
      for (let j = 0; j < nj; j++) {
        const redo = fresh === null || store || workChanged(e, fresh, j);
        const w = redo ? workCost(e, j) : SW[sb + j];
        const wh = redo ? workHr : SWH[sb + j];
        if (redo && store) { SW[sb + j] = w; SWH[sb + j] = wh; }
        tot$[j] += w; totH[j] = wh;
      }
    } else totH.fill(0);
    // The event's exposures: harms that are not counts of days. They fall
    // on the household wherever it is, so `homePresence` does not scale
    // them. Each option's harm is then the unmet needs at home and the
    // exposures; a member's micromorts from all of them together are capped
    // at certainty. Where the household leaves by a way an item opened, the
    // exposures the destination ends stop on the day it leaves.
    const hz = hazards[ev.hz[e]];
    const vv = ev.pv[e], hh = ev.ph[e];
    let xUsd = 0;
    for (let j = 0; j < nj; j++) {
      if (j === 0 || (hz.exit && j >= 1)) xUsd = expose(e, hz, level, j === 0 ? Infinity : Lopt[sb + j]);
      let mm = 0, mmv = 0, hr = 0;
      for (let t = 0; t < nPeople; t++) {
        const r = saturate(homePresence * totP[j * nPeople + t] + xP[t]);
        mm += r; mmv += r * vv[t]; hr += r * hh[t];
      }
      o$[j] = homePresence * tot$[j] + xUsd; oM[j] = mm; oV[j] = mmv; oH[j] = homePresence * totH[j] + xHr + hr;
    }
    if (nj === 1) { res.usd = o$[0]; res.mm = oM[0]; res.mmv = oV[0]; res.hr = oH[0]; return res; }
    // Items that make leaving likelier to be possible, or cheaper.
    let f0 = hz.feasible;
    let keep = 1;
    for (const lf of leaveFx) {
      if (lf.hazards && !lf.hazards.has(hz.id)) continue;
      // Where there is no way out, only an item that opens one counts.
      if (hz.exit && !lf.exit) continue;
      const it = items[lf.i];
      const have = pHave(it, level, hz) * pWorks(it, level, hz);
      if (have <= 0) continue;
      f0 += (1 - f0) * lf.feasible * have;
      keep *= 1 - lf.cost * have;
    }
    // The share able to leave grows with time. Those who become able on a
    // given day take the best of that day and the later ones, or stay.
    // The household leaves when that costs less, in productive hours at the
    // members' hour values and in money, than staying: the hours lost to
    // unmet needs, to death and to working away from home, and what leaving
    // costs.
    let best = 0, bestCost = o$[0] + oV[0], bestUsd = o$[0], bestHr = oH[0];
    let usd = 0, mm = 0, mmv = 0, hr = 0, later = 1 - (1 - f0) * stuckBy[sb + nj - 1];
    const stuck = 1 - later;
    for (let j = nj - 1; j >= 1; j--) {
      const away = homePresence * hz.leaveWork * leaveDays[sb + j];
      const u = o$[j] + homePresence * keep * leaveCost[sb + j] + away * allDv;
      const c = u + oV[j];
      if (c < bestCost) { bestCost = c; best = j; bestUsd = u; bestHr = oH[j] + away * allHd; }
      const before = j === 1 ? 0 : 1 - (1 - f0) * stuckBy[sb + j - 1];
      const mass = later - before;
      usd += mass * bestUsd; mm += mass * oM[best]; mmv += mass * oV[best]; hr += mass * bestHr;
      later = before;
    }
    res.hr = hr + stuck * oH[0];
    res.usd = usd + stuck * o$[0];
    res.mm = mm + stuck * oM[0];
    res.mmv = mmv + stuck * oV[0];
    return res;
  }

  let live = Array.from({ length: E }, (_, e) => e);
  function refresh(level) {
    bump(null);
    for (const e of live) {
      const r = eventHarm(e, null, level, true);
      cur$[e] = r.usd; curM[e] = r.mm; curV[e] = r.mmv; curH[e] = r.hr;
    }
  }

  // Leave out each hazard's least important events, and give their weight to
  // the rest. Called once, with the harm to an unprepared household worked out.
  function prune() {
    const of = hazards.map(() => []);
    for (let e = 0; e < E; e++) of[ev.hz[e]].push(e);
    const out = new Uint8Array(E);
    for (const list of of) {
      const harm = (e) => ev.w[e] * Math.max(0, cur$[e] + curV[e]);
      const all = list.reduce((a, e) => a + harm(e), 0);
      let gone = 0;
      for (const e of list.sort((a, b) => harm(a) - harm(b))) { if (gone + harm(e) > QUICK.drop * all) break; gone += harm(e); out[e] = 1; }
      for (const e of list) ev.w[e] *= out[e] ? 0 : all > 0 ? all / (all - gone) : 1;
    }
    for (const it of items) it.events = it.events.filter((e) => !out[e]);
    for (const lists of [eventsOfNeed, eventsOfChan]) lists.forEach((l, k) => { lists[k] = l.filter((e) => !out[e]); });
    leaveEvents.splice(0, leaveEvents.length, ...leaveEvents.filter((e) => !out[e]));
    live = live.filter((e) => !out[e]);
  }

  function total(level) {
    let usd = 0, mm = 0, mmv = 0, hr = 0;
    for (let e = 0; e < E; e++) { usd += ev.w[e] * cur$[e]; mm += ev.w[e] * curM[e]; mmv += ev.w[e] * curV[e]; hr += ev.w[e] * curH[e]; }
    if (level) for (const it of items) if (it.annual && level[it.i] > 0) { usd += it.annual.usd; mm += it.annual.mm; mmv += it.annual.mmv; hr += it.annual.hr; }
    return { usd, mm, mmv, hr };
  }

  // Harm averted by raising items to new levels. `add` is a list of
  // [itemIndex, newLevel]. With `commit`, the kit and caches are updated.
  // With `byHazard`, the result also carries each hazard's contribution.
  // With `memo`, each event's contribution is kept in it, and a later call
  // with the same memo works out afresh only the events marked in
  // `memo.redo`; the rest are taken from the memo. The sums are made in the
  // same order either way.
  function delta(level, add, { commit = false, byHazard = false, memo = null } = {}) {
    const old = add.map(([i]) => level[i]);
    let needSet = items[add[0][0]].needSet;
    let events = items[add[0][0]].events;
    if (add.length > 1) {
      needSet = new Set();
      const chans = new Set();
      for (const [i] of add) { for (const k of items[i].needSet) needSet.add(k); for (const c of items[i].chanSet) chans.add(c); }
      events = eventsFor(needSet, add.some(([i]) => items[i].leave), chans);
    }
    for (const [i, lv] of add) level[i] = lv;
    bump(add);
    // An array iterates faster than a set in the loop over events below.
    const fresh = [...needSet];
    const needsOnly = !commit && !add.some(([i]) => items[i].chanSet.size || items[i].leave || (review && review.i === i));
    let reuse = false;
    if (memo) {
      if (!memo.ev) memo.ev = new Float64Array(4 * events.length);
      else reuse = true;
    }
    let usd = 0, mm = 0, mmv = 0, hr = 0;
    const per = byHazard ? hazards.map(() => [0, 0, 0]) : null;
    for (let n = 0; n < events.length; n++) {
      const e = events[n];
      let dU, dM, dV, dH;
      if (reuse && !memo.redo[e]) { dU = memo.ev[4 * n]; dM = memo.ev[4 * n + 1]; dV = memo.ev[4 * n + 2]; dH = memo.ev[4 * n + 3]; }
      else {
        const r = eventHarm(e, fresh, level, commit, needsOnly);
        if (r === null) { if (memo) memo.ev.fill(0, 4 * n, 4 * n + 4); continue; }
        dU = ev.w[e] * (cur$[e] - r.usd); dM = ev.w[e] * (curM[e] - r.mm); dV = ev.w[e] * (curV[e] - r.mmv); dH = ev.w[e] * (curH[e] - r.hr);
        if (memo) { memo.ev[4 * n] = dU; memo.ev[4 * n + 1] = dM; memo.ev[4 * n + 2] = dV; memo.ev[4 * n + 3] = dH; }
        if (commit) { cur$[e] = r.usd; curM[e] = r.mm; curV[e] = r.mmv; curH[e] = r.hr; }
      }
      usd += dU; mm += dM; mmv += dV; hr += dH;
      if (per) { const q = per[ev.hz[e]]; q[0] += dU; q[1] += dM; q[2] += dV; }
    }
    add.forEach(([i, lv], n) => {
      const a = items[i].annual;
      if (a && old[n] === 0 && lv > 0) { usd -= a.usd; mm -= a.mm; mmv -= a.mmv; hr -= a.hr; }
    });
    if (!commit) { add.forEach(([i], n) => { level[i] = old[n]; }); bump(add); }
    return { usd, mm, mmv, hr, per, events };
  }

  // Annual cost and upfront outlay of raising an item from one level to
  // another. A personal item's fixed price is paid with the first member's
  // copy only.
  function cost(i, from, to, level) {
    const it = items[i];
    if (it.spec.levels) {
      // The household's whole cost at each amount, as the answers give it.
      const at = (lv, f) => (lv > 0 ? it.spec.levels[Math.min(lv, it.maxLevel) - 1][f] || 0 : 0);
      const step = (f) => (at(to, f) - at(from, f)) * it.share;
      const hours = step('hours'), setupTime = hours * it.hourUsd, spent = step('extra');
      return {
        cost: spent + setupTime, upfront: step('price'), tiedUp: 0, hours, units: (it.unitsAt(to) - it.unitsAt(from)) * it.scale,
        parts: { capital: spent, money: 0, setupTime, upkeepTime: 0, upkeepHours: 0 },
      };
    }
    const stepUnits = it.unitsAt(to) - it.unitsAt(from);
    const units = stepUnits * it.scale;
    const first = from === 0;
    const fixed = first && !(level && it.siblings.some((s) => level[s] > 0));
    const capital = units * it.perUnitCapital + (fixed ? it.fixedCapital : 0);
    const rp = it.runningParts;
    // The yearly cost, split: the purchase spread over its life; money spent
    // on upkeep and storage; and time, to set up (spread over its life) and
    // to keep up.
    const parts = {
      capital,
      money: units * (it.perUnit - it.perUnitCapital) + (first ? rp.money : 0),
      setupTime: (first ? rp.setupTime : 0) + stepUnits * it.perUnitSetup,
      upkeepTime: first ? rp.upkeepTime : 0,
      upkeepHours: first ? it.upkeepHours : 0,
    };
    return {
      // Without a window, the yearly cost; with one, the cost within it.
      cost: units * it.perUnit + stepUnits * it.perUnitSetup + (first ? it.running : 0) + (fixed ? it.fixedCapital : 0),
      upfront: units * it.unitUsd + (fixed ? it.fixedUsd : 0),
      // Money set aside that the household still owns.
      tiedUp: units * it.tiedUsd,
      hours: (first ? it.setupHours : 0) + stepUnits * it.unitHours,
      units,
      parts,
    };
  }

  // Two benefits the reader may choose to count, worked out apart from the
  // events. `ordinaryLife`: the working hours an item gains when there is no
  // disaster. `moneyLost`: the money it saves in a disaster, as a share of
  // what an unprepared household loses there (`moneyLostUsd`), so that all the
  // items together cannot save more than that. Of items that do the same job
  // (`job`), the best one counts.
  const extraItems = settings.ordinaryLife || settings.moneyLost ? items.filter((it) => it.applicable && it.spec.levels) : [];
  // The hours are those of the workers in the household the answers are for:
  // two, or the one person who lives alone.
  const ownHours = people.filter((p) => p.worker).reduce((a, p) => a + p.hour, 0);
  const workersAsked = (it) => ((it.spec.conditions || []).includes('livesAlone') ? 1 : 2);
  function extrasAt(level) {
    const money = hazards.map(() => 0), hours = {}, keep = hazards.map(() => ({}));
    let usd = 0, hr = 0;
    const jobOf = (it) => `${it.spec.job || it.baseId}@${it.person === undefined ? '' : it.person}`;
    for (const it of extraItems) {
      const lv = level[it.i];
      if (lv <= 0) continue;
      const x = it.spec.levels[Math.min(lv, it.maxLevel) - 1], job = jobOf(it), own = it.person === undefined ? null : people[it.person];
      if (settings.ordinaryLife && x.ordinaryHours) {
        const n = workersAsked(it), h = x.ordinaryHours * (own ? own.worker ? 1 : 0 : people.filter((p) => p.worker).length) / n, v = x.ordinaryHours * (own ? (own.worker ? own.hour : 0) : ownHours) / n;
        if (!hours[job] || v > hours[job][0]) hours[job] = [v, h];
      }
      if (settings.moneyLost && x.money) hazards.forEach((hz, h) => {
        const lost = hz.spec.moneyLostUsd, m = x.money[hz.id];
        if (!(lost > 0) || !m) return;
        const f = Math.max(-1, Math.min(0.95, m * it.share / lost));
        if (keep[h][job] === undefined || f > keep[h][job]) keep[h][job] = f;
      });
    }
    for (const [v, h] of Object.values(hours)) { usd += v; hr += h; }
    hazards.forEach((hz, h) => {
      const left = Object.values(keep[h]).reduce((a, f) => a * (1 - f), 1);
      if (left !== 1) money[h] = hz.p * (hz.per === 'window' ? 1 : meanYears) * hz.spec.moneyLostUsd * (hz.spec.moneyPerAdult ? people.filter((q) => q.age !== 'child').length : 1) * (1 - left);
    });
    return { ordinary: usd, hr, money };
  }
  function extras(level, add) {
    if (!extraItems.length) return null;
    const a = extrasAt(level), old = add.map(([i]) => level[i]);
    for (const [i, lv] of add) level[i] = lv;
    const b = extrasAt(level);
    add.forEach(([i], n) => { level[i] = old[n]; });
    const money = b.money.map((x, h) => x - a.money[h]), ordinary = b.ordinary - a.ordinary;
    return { ordinary, hr: b.hr - a.hr, money, usd: ordinary + money.reduce((x, y) => x + y, 0) };
  }

  return {
    extras, timeValue, prepShare, window: win, meanYears, items, needs, hazards, needIds, channelIds, E, people,
    capProviders, refresh, total, delta, cost, prune, liveEvents: () => live.length, hazardOf: (e) => ev.hz[e],
    itemIndex: Object.fromEntries(items.map((it) => [it.id, it.i])),
    newLevel: () => new Int32Array(items.length),
  };
}

// ---------------------------------------------------------------------------
// Ranking
// ---------------------------------------------------------------------------

function ownedLevels(W, settings) {
  const level = W.newLevel();
  for (const [id, lv] of Object.entries(settings.owned || {})) {
    const it = W.items[W.itemIndex[id]];
    if (it && it.applicable) level[it.i] = Math.max(0, Math.min(it.maxLevel, lv === true ? 1 : lv | 0));
  }
  return level;
}

// The candidates open to a kit. For every applicable item not yet at its top
// level: its next few levels and its top one (so that a ladder whose first
// step is worth little but whose third is worth a lot is seen whole),
// together with whatever the item needs in order to work, and with each item
// it is marked as pairing with.
function candidates(W, level) {
  const out = [];
  const index = W.itemIndex;
  // What an item needs in order to work, beyond what is owned.
  const needsOf = (it, extra) => {
    for (const cap of it.requires) {
      const providers = (W.capProviders[cap] || []).filter((p) => W.items[p].applicable);
      if (providers.some((p) => level[p] > 0 || extra.some(([i]) => i === p))) continue;
      if (!providers.length) return false;
      const cheapest = providers.reduce((a, b) => (W.cost(a, 0, 1, level).cost <= W.cost(b, 0, 1, level).cost ? a : b));
      if (cheapest !== it.i) extra.push([cheapest, 1]);
    }
    return true;
  };
  for (const it of W.items) {
    if (!it.applicable || level[it.i] >= it.maxLevel) continue;
    // Of two members alike in every way, the first comes first.
    if (it.twins.some((t) => level[t] === level[it.i])) continue;
    const extra = [];
    if (!needsOf(it, extra)) continue;
    // The next three levels, and the top.
    const next = level[it.i] + 1;
    for (const lv of new Set([next, Math.min(next + 1, it.maxLevel), Math.min(next + 2, it.maxLevel), it.maxLevel])) out.push([[it.i, lv], ...extra]);
    // With the next level of each item it pairs with (food that needs
    // cooking and the fuel to cook it).
    for (const id of it.spec.bundleWith || []) {
      const j = index[id];
      if (j === undefined || !W.items[j].applicable || level[j] >= W.items[j].maxLevel || extra.some(([i]) => i === j)) continue;
      const both = [...extra, [j, level[j] + 1]];
      if (!needsOf(W.items[j], both)) continue;
      out.push([[it.i, next], ...both.filter(([i]) => i !== it.i)]);
    }
  }
  return out;
}

function costOf(W, level, add) {
  const c = { cost: 0, upfront: 0, tiedUp: 0, hours: 0, parts: { capital: 0, money: 0, setupTime: 0, upkeepTime: 0, upkeepHours: 0 } };
  for (const [i, lv] of add) {
    const x = W.cost(i, level[i], lv, level);
    c.cost += x.cost; c.upfront += x.upfront; c.tiedUp += x.tiedUp; c.hours += x.hours;
    for (const k in c.parts) c.parts[k] += x.parts[k];
  }
  return c;
}

function ratioOf(value, cost) {
  if (cost > 0) return value / cost;
  return value > 0 ? Infinity : 0;
}

// See `rank`: how many times below the best a candidate's last known ratio
// must be for it to wait, by the rounds since it was worked out. A shortcut,
// not a proof: the needs left unmet weigh more as others are met, and in the
// households tried a ratio grew at most 1.7 times in one round, 2.4 in five,
// 4 in ten and 7 in all.
const lag = (rounds) => Math.min(20, 3 + rounds);

// A quick ranking corrects each step of each item by what the full calculation
// gives it against the quick one, for a household at the starting settings with
// nothing else (`quickFactors`, worked out when the page is built).
const factorOf = (W, add) => { const it = W.items[add[0][0]], f = it.spec.quickFactors; return f ? f[add[0][1] - 1] : 1; };
const scaleBy = (d, f) => { if (f !== 1) { d.usd *= f; d.mm *= f; d.mmv *= f; d.hr *= f; if (d.per) for (const q of d.per) { q[0] *= f; q[1] *= f; q[2] *= f; } } return d; };
function quickFactors(data, settings) {
  const m = resolveModel(data, null, settings.rankOn === 'mean');
  const value = [false, true].map((quick) => {
    const W = buildWorld(m, settings, quick), level = W.newLevel();
    W.refresh(level);
    if (quick) W.prune();
    const out = {};
    for (const it of W.items) {
      if (!it.applicable || out[it.baseId]) continue;
      const extra = it.requires.map((cap) => (W.capProviders[cap] || []).find((p) => W.items[p].applicable && p !== it.i)).filter((p) => p !== undefined).map((p) => [p, 1]);
      out[it.baseId] = Array.from({ length: it.maxLevel }, (_, n) => { const d = W.delta(level, [[it.i, n + 1], ...extra]); return d.usd + d.mmv; });
    }
    return out;
  });
  return Object.fromEntries(Object.entries(value[0]).map(([id, v]) => [id, v.map((x, n) => { const q = value[1][id][n]; return x > 0 && q > 0 ? Math.max(0.5, Math.min(2, x / q)) : 1; })]));
}

// The list. It is ranked on the middle value of every input, or, with
// settings.rankOn = 'mean', on the average of every input, which is closer to
// what "expected value" means and gives more weight to rare catastrophes.
// With `onEntry`, each entry is passed on as soon as it is taken, with the
// parts of the result known before the first (`head`), so a page can show
// the top of the list while the rest is worked out. With `reuse` false,
// every candidate is worked out afresh after any entry acting on needs is
// taken: slower, and the reference against which the test checks the
// shortcut.
function rank(data, settings, options = {}) {
  const steps = rankSteps(data, settings, options);
  for (;;) { const s = steps.next(); if (s.done) return s.value; }
}

// The same in small steps, so that a page can do other things in between, or
// drop the ranking for a newer one. It yields `null` after each piece of work
// and, in a quick ranking, once the whole result so far when only items far
// from paying are left.
function* rankSteps(data, settings, { onEntry = null, reuse = true, quick = false } = {}) {
  const m = resolveModel(data, null, settings.rankOn === 'mean');
  const W = buildWorld(m, settings, quick);
  W.refresh(W.newLevel());
  if (quick) W.prune();
  const baseline = W.total(null);
  const level = ownedLevels(W, settings);
  W.refresh(level);
  const start = W.total(level);
  const head = {
    timeValueUsdPerHour: W.timeValue,
    // The share of preparation time taken from work.
    prepWorkShare: W.prepShare,
    // The window's lengths and weights, or null where the data have none
    // and every figure is a yearly one.
    window: W.window, meanYears: W.meanYears,
    harm: { unprepared: baseline, start },
    // `per`: whether `p` is the household's chance over two years (a form
    // of a cause) or a yearly probability.
    // `hourMultiplier`, `multiplierDays`: for that many days after the
    // event starts, an hour of work counts that many times.
    hazards: W.hazards.map((hz) => ({ id: hz.id, p: hz.p, per: hz.per, hourMultiplier: hz.mult, multiplierDays: hz.multDays, awakens: hz.awakens })),
    people: W.people.map((p) => ({ key: p.key, label: p.label, age: p.age, worker: p.worker, hourValueUsd: p.hour, hoursPerYear: p.hoursYear, workDayUsd: p.ownDv })),
    events: W.liveEvents(),
  };
  const entries = [];
  let cumUpfront = 0, cumCost = 0;
  // A candidate's value is kept from one round to the next, with its parts
  // event by event. Taking an entry changes the stored harm only in the
  // events it acts on, so another candidate's parts are worked out afresh
  // only for those of its events; all of it if the two share an item, or
  // either changes how reliable other items are.
  const cache = new Map();
  const E = W.E;
  const touched = (add) => {
    const t = { needs: false, chans: new Set(), all: false, stocks: new Set() };
    for (const [i] of add) {
      const it = W.items[i];
      if (it.needSet.size || it.leave) t.needs = true;
      // The needs it supplies or makes possible to meet: there one item can
      // make another worth far more (a stove and food to cook).
      if (it.requires.length || it.leave || (it.spec.effects || []).some((fx) => fx.type !== 'reduce')) { for (const k of it.needSet) t.stocks.add(k); if (it.leave) t.stocks.add(-1); }
      for (const c of it.chanSet) t.chans.add(c);
      if (it.spec.effects && it.spec.effects.some((fx) => fx.type === 'review')) t.all = true;
    }
    return t;
  };
  const push = (add, c, d, b) => {
    cumUpfront += c.upfront; cumCost += c.cost;
    const value = d.usd + d.mmv + (b ? b.usd : 0);
    const byHazard = W.hazards
      .map((hz, h) => ({ id: hz.id, p: hz.p, per: hz.per, value: d.per[h][0] + d.per[h][2] + (b ? b.money[h] : 0) }))
      .filter((x) => Math.abs(x.value) > 1e-12)
      .sort((a, b) => b.value - a.value);
    // The probability of the main hazard (yearly, or over two years for a
    // form of a cause) at which this entry breaks even.
    let breakEven = null;
    if (byHazard.length && byHazard[0].value > 0) {
      const top = byHazard[0];
      const need = c.cost - (value - top.value);
      breakEven = { hazard: top.id, per: top.per, probability: need <= 0 ? 0 : top.p * need / top.value, current: top.p };
    }
    if (b && b.ordinary) byHazard.push({ id: 'ordinaryLife', value: b.ordinary });
    if (b) byHazard.sort((x, y) => y.value - x.value);
    entries.push({
      items: add.map(([i, lv]) => {
        const it = W.items[i];
        return { id: it.baseId, key: it.id, person: it.person === undefined ? null : W.people[it.person].key, level: lv, label: it.ladder ? it.ladder[lv - 1].label : null, units: it.unitsAt(lv) * it.scale };
      }),
      add: add.map(([i, lv]) => [W.items[i].id, lv]),
      upfrontUsd: c.upfront, tiedUpUsd: c.tiedUp, setupHours: c.hours, costUsd: c.cost, costParts: c.parts,
      // Productive hours kept (not raised by any multiplier), the risk of
      // death averted, and the value of both in dollars.
      // With them, `ordinaryUsd`: the work it gains in ordinary life, and
      // `moneyUsd`: the money it saves in disasters.
      ...(b ? { ordinaryUsd: b.ordinary, ordinaryHours: b.hr, moneyUsd: b.usd - b.ordinary } : {}),
      hoursAverted: d.hr + (b ? b.hr : 0), micromorts: d.mm, valueUsd: value,
      // The part of the value that is not a risk of death: lost work, and
      // what leaving costs.
      workUsd: d.usd,
      ratio: ratioOf(value, c.cost),
      byHazard, breakEven,
      cumulativeUpfrontUsd: cumUpfront, cumulativeCostUsd: cumCost,
    });
    if (onEntry) onEntry(entries[entries.length - 1], head);
  };
  const whole = () => ({
    entries: entries.slice(),
    timeValueUsdPerHour: head.timeValueUsdPerHour,
    prepWorkShare: head.prepWorkShare,
    window: head.window, meanYears: head.meanYears,
    harm: { ...head.harm, end: W.total(level) },
    hazards: head.hazards,
    people: head.people,
    events: head.events,
  });
  // The rest of a quick ranking: each item once, at its best step, given what
  // has been taken, from the best to the worst.
  function* finish(open) {
    const bestOf = new Map();
    for (const x of open) {
      const i = x.add[0][0], ratio = ratioOf(valueOf(x), x.c.cost);
      if (!bestOf.has(i) || ratio > bestOf.get(i).ratio) bestOf.set(i, { x, ratio });
    }
    const rest = [];
    for (const [i, { x }] of bestOf) {
      // From what is known of it: nothing is worked out again.
      const h = x.hit, f = factorOf(W, x.add), per = W.hazards.map(() => [0, 0, 0]);
      h.events.forEach((e, n) => { const q = per[W.hazardOf(e)]; for (let j = 0; j < 3; j++) q[j] += f * h.memo.ev[4 * n + j]; });
      const d = { usd: h.usd, mm: h.mm, mmv: h.mmv, hr: h.hr, per };
      rest.push([ratioOf(valueOf(x), x.c.cost), x.add, x.c, d, x.b]);
      for (const it of W.items) {
        if (!it.twins.includes(i) || level[it.i] !== level[i]) continue;
        const add = [[it.i, x.add[0][1]], ...x.add.slice(1)];
        rest.push([rest[rest.length - 1][0], add, x.c, d, x.b]);
      }
    }
    for (const [, add, c, d, b] of rest.sort((a, b) => b[0] - a[0])) push(add, c, d, b);
  }
  // Take an entry, and mark what it changes for the other candidates.
  const valueOf = (x) => x.hit.usd + x.hit.mmv + (x.b ? x.b.usd : 0);
  const take = (add, c) => {
    const b = W.extras(level, add);
    const d = W.delta(level, add, { commit: true, byHazard: true });
    if (quick) scaleBy(d, factorOf(W, add));
    const took = touched(add);
    const tookItems = add.map(([i]) => i);
    const changed = new Uint8Array(E);
    for (const e of d.events) changed[e] = 1;
    for (const hit of cache.values()) {
      if (!reuse ? took.all || hit.t.all || (took.needs && hit.t.needs) || [...hit.t.chans].some((c) => took.chans.has(c))
        : took.all || hit.t.all || hit.items.some((i) => tookItems.includes(i))) {
        hit.memo = {}; hit.fresh = false; hit.known = false;
        continue;
      }
      let shareEvent = false;
      for (const e of hit.events) if (changed[e]) { shareEvent = true; break; }
      if (!shareEvent) continue;
      hit.fresh = false;
      for (const k of hit.t.stocks) if (took.stocks.has(k)) { hit.known = false; break; }
      if (!hit.memo.ev) continue;
      if (!hit.memo.redo) hit.memo.redo = new Uint8Array(E);
      for (const e of d.events) hit.memo.redo[e] = 1;
    }
    push(add, c, d, b);
  };
  for (;;) {
    const cands = candidates(W, level);
    if (!cands.length) break;
    const open = cands.map((add) => {
      const key = add.map((a) => a.join(':')).join('+');
      let hit = cache.get(key);
      if (!hit) {
        hit = { memo: {}, t: touched(add), items: add.map(([i]) => i), fresh: false, known: false };
        cache.set(key, hit);
      }
      return { add, hit, c: costOf(W, level, add), b: W.extras(level, add) };
    });
    const ratioNow = (x) => ratioOf(valueOf(x), x.c.cost);
    const work = (x) => {
      const { hit } = x;
      const r = W.delta(level, x.add, { memo: hit.memo });
      if (quick) scaleBy(r, factorOf(W, x.add));
      hit.usd = r.usd; hit.mm = r.mm; hit.mmv = r.mmv; hit.hr = r.hr; hit.fresh = true; hit.known = true; hit.round = entries.length;
      hit.events = r.events;
      if (hit.memo.redo) hit.memo.redo.fill(0);
    };
    // A candidate whose last known ratio is far below the best one is left
    // for a later round: the entries taken since then, acting on other needs,
    // raise it by less than `lag` times.
    let top = -Infinity;
    for (const x of open) {
      if (!x.hit.fresh && (!reuse || !x.hit.known)) { work(x); yield null; }
      if (x.hit.fresh) top = Math.max(top, ratioNow(x));
    }
    const stale = open.filter((x) => !x.hit.fresh).map((x) => [ratioNow(x) * (quick ? QUICK.lag : lag(entries.length - x.hit.round)), x]).sort((a, b) => b[0] - a[0]);
    for (const [r, x] of stale) {
      if (top > 0 && r < top) break;
      work(x);
      yield null;
      top = Math.max(top, ratioNow(x));
    }
    let best = null;
    for (const x of open) {
      if (!x.hit.fresh) continue;
      const value = valueOf(x), ratio = ratioNow(x);
      if (!best || ratio > best.ratio || (ratio === best.ratio && value > best.value)) best = { add: x.add, c: x.c, value, ratio };
    }
    const { add, c } = best;
    if (quick && best.ratio < QUICK.stop) { yield whole(); yield* finish(open); break; }
    const was = level[add[0][0]];
    take(add, c);
    yield null;
    // The copies of members who are alike follow at once.
    if (quick && add.length === 1) {
      for (const it of W.items) {
        if (!it.twins.includes(add[0][0]) || level[it.i] !== was) continue;
        const copy = [[it.i, add[0][1]]];
        take(copy, costOf(W, level, copy));
      }
    }
  }
  return whole();
}

// How sure is each entry? Samples every uncertain parameter, replays the
// ranked order, and reports the spread of each entry's ratio.
// With `raw`, returns each entry's sampled ratios instead of their summary.
function robustness(data, settings, order, { samples = 200, seed = 1, raw = false, sums = null, quick = false } = {}) {
  const ratios = order.map(() => []);
  for (let s = 0; s < samples; s++) {
    const m = resolveModel(data, normalFrom(mulberry32(seed * 7919 + s)));
    const W = buildWorld(m, settings, quick);
    const level = ownedLevels(W, settings);
    W.refresh(level);
    if (quick) W.prune();
    order.forEach((step, n) => {
      const add = step.add.map(([id, lv]) => [W.itemIndex[id], lv]);
      const c = costOf(W, level, add), b = W.extras(level, add);
      const d = W.delta(level, add, { commit: true });
      if (quick) scaleBy(d, factorOf(W, add));
      if (b) d.usd += b.usd;
      ratios[n].push(ratioOf(d.usd + d.mmv, c.cost));
      // For checking averages: total value and total cost over the samples.
      if (sums) { sums[n] ||= { value: 0, cost: 0 }; sums[n].value += d.usd + d.mmv; sums[n].cost += c.cost; }
    });
  }
  if (raw) return ratios;
  return ratios.map((list) => {
    const sorted = [...list].sort((a, b) => a - b);
    const at = (p) => sorted[Math.min(sorted.length - 1, Math.floor(p * sorted.length))];
    return { p05: at(0.05), p50: at(0.5), p95: at(0.95), pAbove1: list.filter((x) => x > 1).length / list.length };
  });
}

function defaultSettings(data) {
  return JSON.parse(JSON.stringify(data.defaults));
}

// How sure each entry of the list is, worked out on a thread of its own.
// tools/build-page.mjs puts the engine in front of this and writes both to a
// file beside the page (a worker made from a blob: URL would be refused by the
// site's Content-Security-Policy header). The page first sends {data}, then
// {job, settings, order}; this thread answers with {job, sure}. It works in
// slices, between which a newer job is picked up.

const SLICE = 1, SAMPLES = 40;
let current = 0;
let DATA = null;

onmessage = (ev) => {
  if (ev.data.data) { DATA = ev.data.data; return; }
  const { job, settings, order } = ev.data;
  current = job;
  const all = order.map(() => []);
  let done = 0;
  const step = () => {
    if (job !== current) return;
    const part = robustness(DATA, settings, order, { samples: SLICE, seed: 1 + done, raw: true, quick: true });
    part.forEach((list, i) => all[i].push(...list));
    done += SLICE;
    if (done >= SAMPLES) postMessage({ job, sure: all.map((list) => ({ pAbove1: list.filter((x) => x > 1).length / list.length })) });
    else setTimeout(step, 0);
  };
  setTimeout(step, 0);
};
