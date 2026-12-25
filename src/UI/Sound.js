let context;

// 音を出せない環境では、黙って何もしない
export const playNotes = (volume) => (noteMs) => (notes) => () => {
  try {
    context ??= new AudioContext();
    context.resume();
    notes.forEach((hertz, index) => {
      const start = context.currentTime + (index * noteMs) / 1000;
      const end = start + noteMs / 1000;
      const oscillator = context.createOscillator();
      const gain = context.createGain();
      oscillator.type = "triangle";
      oscillator.frequency.value = hertz;
      gain.gain.setValueAtTime(volume, start);
      gain.gain.linearRampToValueAtTime(0, end);
      oscillator.connect(gain).connect(context.destination);
      oscillator.start(start);
      oscillator.stop(end);
    });
  } catch {}
};
