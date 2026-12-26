// このファイルは output/UI.Sound/ に写されるので、そこからも届く道筋で書く
import { render } from "../../src/UI/Synth.js";

let context;
let output;
const buffers = new Map();

// 曲の先の部分を予約する長さと、予約を足す間隔(秒)。隠れた画面では間隔が1秒に延びる
const AHEAD = 2.5;
const EVERY = 0.5;

const open = () => {
  if (!context) {
    context = new AudioContext();
    output = context.createDynamicsCompressor();
    output.connect(context.destination);
  }
  context.resume();
};

// 同じ音は1度だけ計算する
const bufferOf = ({ instrument, hertz, seconds }) => {
  const length = instrument.kind === "wind" ? seconds : 0;
  const key = `${instrument.id}/${hertz.toFixed(2)}/${length.toFixed(3)}`;
  if (!buffers.has(key)) {
    const samples = render(instrument, hertz, seconds, context.sampleRate);
    const buffer = context.createBuffer(1, samples.length, context.sampleRate);
    buffer.copyToChannel(samples, 0);
    buffers.set(key, buffer);
  }
  return buffers.get(key);
};

const schedule = (target, volume, note, when) => {
  const source = context.createBufferSource();
  const gain = context.createGain();
  source.buffer = bufferOf(note);
  gain.gain.value = volume * note.instrument.gain;
  source.connect(gain).connect(target);
  source.start(when);
};

// 音を出せない環境では、黙って何もしない
const quietly = (run) => () => {
  try {
    run();
  } catch {}
};

export const playNotes = (volume) => (notes) =>
  quietly(() => {
    open();
    const start = context.currentTime + 0.01;
    for (const note of notes) schedule(output, volume, note, start + note.at);
  });

let music;

const stop = () => {
  if (!music) return;
  clearInterval(music.timer);
  music.gain.gain.setTargetAtTime(0, context.currentTime, 0.1);
  const { gain } = music;
  setTimeout(() => gain.disconnect(), 800);
  music = undefined;
};

// 曲を順に流し、最後まで行ったら最初に戻る。空の一覧なら止める
export const playTunes = (volume) => (tunes) =>
  quietly(() => {
    stop();
    if (tunes.length === 0) return;
    open();
    const gain = context.createGain();
    gain.gain.value = volume;
    gain.connect(output);
    const playing = { gain, tune: 0, note: 0, start: context.currentTime + 0.2 };
    const fill = () => {
      const until = context.currentTime + AHEAD;
      for (;;) {
        const { notes, seconds } = tunes[playing.tune];
        if (playing.note === notes.length) {
          if (playing.start + seconds > until) return;
          playing.start += seconds;
          playing.tune = (playing.tune + 1) % tunes.length;
          playing.note = 0;
          continue;
        }
        const note = notes[playing.note];
        if (playing.start + note.at > until) return;
        schedule(gain, 1, note, Math.max(context.currentTime, playing.start + note.at));
        playing.note++;
      }
    };
    fill();
    music = { gain, timer: setInterval(quietly(fill), EVERY * 1000) };
  });

export const setMusicVolume = (volume) => () => music?.gain.gain.setTargetAtTime(volume, context.currentTime, 0.05);

// 画面が隠れている間は、曲も止める
export const followVisibility = () =>
  document.addEventListener("visibilitychange", () => {
    if (!context) return;
    if (document.hidden) context.suspend();
    else context.resume();
  });
