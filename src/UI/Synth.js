// 和楽器の音を計算で作る。音のファイルは使わない。
// どの関数も、秒数と周波数から波形(-1〜1)の配列を返すだけで、再生はしない。

// 同じ音がいつも同じ波形になるよう、種を決めた乱数を使う
const noise = (seed) => () => {
  seed = (Math.imul(seed, 1664525) + 1013904223) | 0;
  return seed / 2147483648;
};

const wave = (rate, seconds, sample) => {
  const out = new Float32Array(Math.ceil(rate * seconds));
  for (let n = 0; n < out.length; n++) out[n] = sample(n / rate, n);
  return out;
};

// 途中で切っても雑音にならないよう、終わりを滑らかに消す
const fadeOut = (out, rate, seconds) => {
  const count = Math.min(out.length, Math.round(rate * seconds));
  for (let n = 0; n < count; n++) out[out.length - 1 - n] *= n / count;
  return out;
};

const normalize = (out) => {
  let peak = 0;
  for (const value of out) peak = Math.max(peak, Math.abs(value));
  if (peak > 0) for (let n = 0; n < out.length; n++) out[n] /= peak;
  return out;
};

// 弦をはじく音(Karplus-Strong)。drive を上げると、三味線の「さわり」のように濁る
const string = ({ decay, brightness, pluck, drive }, hertz, _beat, rate) => {
  const period = rate / hertz;
  const random = noise(7);
  const burst = Math.ceil(period);
  const excitation = new Float32Array(burst);
  for (let n = 0, last = 0; n < burst; n++) excitation[n] = last += brightness * (random() - last);
  const comb = Math.round(period * pluck);
  const out = new Float32Array(Math.ceil(rate * decay));
  const loss = 10 ** (-3 / (hertz * decay));
  // 隣と平均する分の遅れ(0.5)を引いて、音の高さを合わせる
  const delay = period - 0.5;
  const whole = Math.floor(delay);
  const part = delay - whole;
  const at = (n) => (n >= 0 ? out[n] : 0);
  for (let n = 0; n < out.length; n++) {
    const pushed = (excitation[n] ?? 0) - (excitation[n - comb] ?? 0);
    const back = n - whole;
    const early = at(back) * (1 - part) + at(back - 1) * part;
    const late = at(back - 1) * (1 - part) + at(back - 2) * part;
    out[n] = pushed + loss * 0.5 * (early + late);
  }
  normalize(out);
  if (drive > 0) for (let n = 0; n < out.length; n++) out[n] = Math.tanh(out[n] * (1 + drive * 4));
  return fadeOut(normalize(out), rate, 0.05);
};

// 息で鳴らす音。下からしゃくり上げ、伸ばすと揺れる
const wind = ({ attack, release, breath, vibrato, overtone }, hertz, beat, rate) => {
  const random = noise(11);
  let phase = 0;
  let air = 0;
  return wave(rate, beat + release, (t) => {
    const sway = vibrato * Math.min(1, Math.max(0, t - 0.35) / 0.5) * Math.sin(2 * Math.PI * 5 * t);
    const scoop = -0.03 * Math.exp(-t / 0.05);
    phase += (2 * Math.PI * hertz * (1 + scoop + sway)) / rate;
    air += 0.25 * (random() - air);
    const shape = Math.min(1, t / attack) * (t > beat ? Math.max(0, 1 - (t - beat) / release) : 1);
    const tone = Math.sin(phase) + overtone * Math.sin(2 * phase) + overtone * 0.4 * Math.sin(3 * phase);
    return (0.6 * tone + breath * air * (1 + 2 * Math.exp(-t / 0.06))) * shape * 0.7;
  });
};

// 皮を打つ音。bend が正なら下がり(太鼓)、負なら上がる(鼓)
const drum = ({ decay, bend, bendTime, click }, hertz, _beat, rate) => {
  const random = noise(13);
  let phase = 0;
  const out = wave(rate, decay, (t) => {
    phase += (2 * Math.PI * hertz * (1 + bend * Math.exp(-t / bendTime))) / rate;
    return Math.sin(phase) * Math.exp((-5 * t) / decay) + click * random() * Math.exp(-t / 0.008);
  });
  return fadeOut(normalize(out), rate, 0.02);
};

// 木や金属を打つ音。stretch が 1 から離れるほど、鐘のように濁る
const struck = ({ decay, partials, stretch, click }, hertz, _beat, rate) => {
  const random = noise(17);
  const out = wave(rate, decay, (t) => {
    let sum = click * random() * Math.exp(-t / 0.003);
    for (let k = 1; k <= partials; k++)
      sum += (Math.sin(2 * Math.PI * hertz * k ** stretch * t) * Math.exp((-5 * t * k) / decay)) / k;
    return sum;
  });
  return fadeOut(normalize(out), rate, 0.02);
};

const kinds = { string, wind, drum, struck };

// 楽器の1音を波形にする。beat は、音を伸ばす秒数
export const render = ({ kind, params }, hertz, beat, rate) => kinds[kind](params, hertz, beat, rate);
