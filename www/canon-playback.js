document.addEventListener('DOMContentLoaded', () => {
  const data = document.getElementById('canon_play_data');
  const play = document.getElementById('canon_play');
  const stop = document.getElementById('canon_stop');
  const status = document.getElementById('canon_play_status');
  if (!data || !play || !stop || !status) return;

  let context, output, timer, score;
  let generation = 0;
  const oscillators = new Set();

  function silence() {
    generation++;
    clearTimeout(timer);
    oscillators.forEach(oscillator => {
      oscillator.onended = null;
      oscillator.stop();
      oscillator.disconnect();
    });
    oscillators.clear();
    if (output) output.disconnect();
    output = null;
    stop.disabled = true;
    status.textContent = '';
  }

  function updateScore() {
    silence();
    try { score = JSON.parse(data.textContent); }
    catch { score = null; }
    play.disabled = !score?.notes?.length;
  }

  new MutationObserver(updateScore).observe(data, {childList: true, subtree: true, characterData: true});
  window.jQuery(document).on('shiny:disconnected', silence);
  document.getElementById('run')?.addEventListener('click', silence);
  stop.addEventListener('click', silence);

  play.addEventListener('click', async () => {
    silence();
    if (!score?.notes?.length) return;
    const token = generation;
    try {
      context ??= new AudioContext();
      await context.resume();
      if (token !== generation) return;
      output = context.createGain();
      const voices = new Set(score.notes.map(note => note.voice));
      output.gain.value = 0.55 / Math.max(1, voices.size);
      output.connect(context.destination);

      const secondsPerBeat = 60 / score.tempo;
      const start = context.currentTime + 0.06;
      let end = start;
      for (const note of score.notes) {
        const time = start + note.onset * secondsPerBeat;
        const duration = note.duration * secondsPerBeat;
        const release = Math.min(0.06, duration / 3);
        const oscillator = context.createOscillator();
        const envelope = context.createGain();
        oscillator.type = 'triangle';
        oscillator.frequency.value = 440 * 2 ** ((note.pitch - 69) / 12);
        envelope.gain.setValueAtTime(0, time);
        envelope.gain.linearRampToValueAtTime(0.8, time + Math.min(0.012, duration / 3));
        envelope.gain.setTargetAtTime(0, time + duration - release, release / 5);
        oscillator.connect(envelope);
        envelope.connect(output);
        oscillator.start(time);
        oscillator.stop(time + duration);
        oscillator.onended = () => {
          oscillator.disconnect();
          envelope.disconnect();
          oscillators.delete(oscillator);
        };
        oscillators.add(oscillator);
        end = Math.max(end, time + duration);
      }

      stop.disabled = false;
      status.textContent = ' Soitetaan…';
      timer = setTimeout(silence, Math.max(0, end - context.currentTime) * 1000 + 100);
    } catch {
      silence();
      status.textContent = ' Äänentoistoa ei voitu käynnistää.';
    }
  });
  updateScore();
});
