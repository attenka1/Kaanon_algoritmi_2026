document.addEventListener('DOMContentLoaded', () => {
  const data = document.getElementById('canon_play_data');
  const program = document.getElementById('canon_gm_program');
  const play = document.getElementById('canon_play');
  const stop = document.getElementById('canon_stop');
  const status = document.getElementById('canon_play_status');
  if (!data || !program || !play || !stop || !status) return;

  let context, assets, score;
  const synths = [];
  const loading = [];
  let generation = 0;
  let timers = [];

  async function loadSynth(port) {
    const AudioContext = window.AudioContext || window.webkitAudioContext;
    const Synth = window.ChordChainSoundFont?.WorkletSynthesizer;
    if (!AudioContext || !Synth) throw new Error('General MIDI synthesizer unavailable');
    context ??= new AudioContext({sampleRate: 44100});
    await context.resume();
    if (synths[port]) return synths[port];
    if (!assets) {
      assets = (async () => {
        await context.audioWorklet.addModule('canon-gm/spessasynth/spessasynth_processor.min.js');
        const response = await fetch('canon-gm/soundfonts/GeneralUser-GS.sf2');
        if (!response.ok) throw new Error('GeneralUser GS SoundFont unavailable');
        return response.arrayBuffer();
      })().catch(error => {
        assets = null;
        throw error;
      });
    }
    if (!loading[port]) {
      loading[port] = (async () => {
        const soundBank = await assets;
        const player = new Synth(context, {eventsEnabled: false, oneOutput: false});
        try {
          player.connect(context.destination);
          await player.isReady;
          await player.soundBankManager.addSoundBank(soundBank.slice(0), 'GeneralUser-GS');
          synths[port] = player;
          return player;
        } catch (error) {
          player.destroy();
          throw error;
        }
      })().finally(() => { loading[port] = null; });
    }
    return loading[port];
  }

  function silence() {
    generation++;
    timers.forEach(clearTimeout);
    timers = [];
    synths.forEach(player => player.stopAll(true));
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
      const voices = [...new Set(score.notes.map(note => note.voice))];
      const players = await Promise.all(
        Array.from({length: Math.ceil(voices.length / 15)}, (_, port) => loadSynth(port))
      );
      if (token !== generation) return;
      const channels = new Map(voices.map((voice, index) => {
        const slot = index % 15;
        return [voice, {player: players[Math.floor(index / 15)], channel: slot < 9 ? slot : slot + 1}];
      }));
      for (const {player, channel} of channels.values()) {
        player.programChange(channel, gmProgram);
        player.controllerChange(channel, 7, 96);
      }

      const msPerBeat = 60000 / score.tempo;
      const events = score.notes.flatMap(note => {
        const {player, channel} = channels.get(note.voice);
        return [
          {time: note.onset * msPerBeat, on: 1, player, channel, pitch: note.pitch},
          {time: (note.onset + note.duration) * msPerBeat, on: 0, player, channel, pitch: note.pitch}
        ];
      });
      // Release a note before a new attack of the same pitch and voice.
      events.sort((a, b) => a.time - b.time || a.on - b.on);
      timers = events.map(({time, on, player, channel, pitch}) => setTimeout(() => {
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
      console.warn('Kaanonketju General MIDI:', error);
    }
  });
  updateScore();
});
