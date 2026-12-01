(() => {
  function bind() {
    const plot = document.getElementById('kaanoni-character-plot');
    if (!plot || plot.dataset.bound) return;
    plot.dataset.bound = 'true';
    const line = plot.querySelector('polyline');
    const cursor = plot.querySelector('circle');
    const divisions = 100;
    const values = Array.from({length: divisions + 1}, (_, i) => 1 - i / divisions);
    const left = 112, top = 14, width = 650, height = 152;
    let previous = null;
    let keyboardIndex = 0;

    function redraw() {
      line.setAttribute('points', values.map((value, i) =>
        `${left + width * i / divisions},${top + height * (1 - value)}`).join(' '));
      cursor.setAttribute('cx', left + width * keyboardIndex / divisions);
      cursor.setAttribute('cy', top + height * (1 - values[keyboardIndex]));
      document.getElementById('kaanoni-character-value').textContent =
        `${keyboardIndex} % · ${values[keyboardIndex].toFixed(2).replace('.', ',')}`;
    }

    function send() {
      window.Shiny?.setInputValue('browser_kaanoni_character_curve', values.slice(), {priority: 'event'});
    }

    function draw(event) {
      const point = plot.createSVGPoint();
      point.x = event.clientX;
      point.y = event.clientY;
      const local = point.matrixTransform(plot.getScreenCTM().inverse());
      const clamp = value => Math.max(0, Math.min(1, value));
      const index = Math.round(divisions * clamp((local.x - left) / width));
      const value = clamp(1 - (local.y - top) / height);
      if (previous && index !== previous.index) {
        for (let i = Math.min(index, previous.index); i <= Math.max(index, previous.index); i++) {
          const fraction = (i - previous.index) / (index - previous.index);
          values[i] = previous.value + fraction * (value - previous.value);
        }
      }
      values[index] = value;
      previous = {index, value};
      keyboardIndex = index;
      redraw();
    }

    plot.addEventListener('pointerdown', event => {
      if (!event.isPrimary || event.button !== 0 || !event.target.closest('.kaanoni-curve-area')) return;
      plot.setPointerCapture(event.pointerId);
      plot.focus();
      draw(event);
    });
    plot.addEventListener('pointermove', event => {
      if (plot.hasPointerCapture(event.pointerId)) draw(event);
    });
    plot.addEventListener('lostpointercapture', () => {
      previous = null;
      send();
    });
    plot.addEventListener('keydown', event => {
      const {key} = event;
      if (!['ArrowLeft', 'ArrowRight', 'ArrowUp', 'ArrowDown', 'Home', 'End'].includes(key)) return;
      event.preventDefault();
      if (key === 'Home') keyboardIndex = 0;
      if (key === 'End') keyboardIndex = divisions;
      if (key === 'ArrowLeft') keyboardIndex = Math.max(0, keyboardIndex - 1);
      if (key === 'ArrowRight') keyboardIndex = Math.min(divisions, keyboardIndex + 1);
      if (key === 'ArrowUp' || key === 'ArrowDown') {
        values[keyboardIndex] = Math.max(0, Math.min(1,
          values[keyboardIndex] + (key === 'ArrowUp' ? 0.05 : -0.05)));
        send();
      }
      redraw();
    });
    document.getElementById('kaanoni-character-reset').addEventListener('click', () => {
      values.forEach((_, i) => { values[i] = 1 - i / divisions; });
      redraw();
      send();
    });
    redraw();
    window.jQuery(document).on('shiny:connected', send);
  }

  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', bind);
  else bind();
})();
