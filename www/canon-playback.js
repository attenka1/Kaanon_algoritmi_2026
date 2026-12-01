document.addEventListener('DOMContentLoaded', () => {
  const data = document.getElementById('canon_play_data');
  const program = document.getElementById('canon_gm_program');
  const play = document.getElementById('canon_play');
  const stop = document.getElementById('canon_stop');
  const status = document.getElementById('canon_play_status');
  if (!data || !program || !play || !stop || !status) return;

  let context, synth, loading, score;
  let generation = 0;
  let timers = [];

  async function loadSynth() {
    const AudioContext = window.AudioContext || window.webkitAudioContext;
    const Synth = window.ChordChainSoundFont?.WorkletSynthesizer;
    if (!AudioContext || !Synth) throw new Error('General MIDI synthesizer unavailable');
    context ??= new AudioContext({sampleRate: 44100});
    await context.resume();
    if (synth) return synth;
    if (!loading) {
      loading = (async () => {
        await context.audioWorklet.addModule('canon-gm/spessasynth/spessasynth_processor.min.js');
        const response = await fetch('canon-gm/soundfonts/GeneralUser-GS.sf2');
        if (!response.ok) throw new Error('GeneralUser GS SoundFont unavailable');
        const soundBank = await response.arrayBuffer();
        const player = new Synth(context, {eventsEnabled: false, oneOutput: false});
        try {
          player.connect(context.destination);
          await player.isReady;
          await player.soundBankManager.addSoundBank(soundBank, 'GeneralUser-GS');
          synth = player;
          return synth;
        } catch (error) {
          player.destroy();
          throw error;
        }
      })().finally(() => { loading = null; });
    }
    return loading;
  }

  function silence() {
    generation++;
    timers.forEach(clearTimeout);
    timers = [];
    synth?.stopAll(true);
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
  window.jQuery(program).on('change', silence);
  document.getElementById('run')?.addEventListener('click', silence);
  stop.addEventListener('click', silence);

  play.addEventListener('click', async () => {
    silence();
    if (!score?.notes?.length) return;
    const token = generation;
    const gmProgram = Number(program.value);
    status.textContent = ' Ladataan General MIDI -ääniä…';
    stop.disabled = false;
    try {
      const player = await loadSynth();
      if (token !== generation) return;
      const voices = [...new Set(score.notes.map(note => note.voice))];
      const channels = new Map(voices.map((voice, i) => [voice, i]));
      for (const channel of channels.values()) {
        player.programChange(channel, gmProgram);
        player.controllerChange(channel, 7, 96);
      }

      const msPerBeat = 60000 / score.tempo;
      const events = score.notes.flatMap(note => {
        const channel = channels.get(note.voice);
        return [
          {time: note.onset * msPerBeat, on: 1, channel, pitch: note.pitch},
          {time: (note.onset + note.duration) * msPerBeat, on: 0, channel, pitch: note.pitch}
        ];
      });
      // Release a note before a new attack of the same pitch and voice.
      events.sort((a, b) => a.time - b.time || a.on - b.on);
      timers = events.map(({time, on, channel, pitch}) => setTimeout(() => {
        if (token !== generation) return;
        if (on) player.noteOn(channel, pitch, 84);
        else player.noteOff(channel, pitch);
      }, time));
      timers.push(setTimeout(() => {
        if (token === generation) {
          timers = [];
          stop.disabled = true;
          status.textContent = '';
        }
      }, events.at(-1).time + 700));
      status.textContent = ' Soitetaan…';
    } catch (error) {
      if (token !== generation) return;
      silence();
      status.textContent = ' General MIDI -ääntä ei voitu ladata. Tarkista ChordChainin SoundFont-tiedostot.';
      console.warn('Kaanoniketju General MIDI:', error);
    }
  });
  updateScore();
});
