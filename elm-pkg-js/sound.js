// Sound effects for the Sound.elm ports, using the Web Audio API.
// Browsers keep the audio context suspended until the player clicks, touches or
// presses a key, so it is resumed on those.

exports.init = async function (app) {
  // init can run again after a hot deploy, so reuse the context and decoded sounds
  const state = (window.__gameSound = window.__gameSound || {
    ctx: new (window.AudioContext || window.webkitAudioContext)(),
    buffers: {},
    muted: false,
  });
  const ctx = state.ctx;

  const resume = () => {
    if (ctx.state !== "running") ctx.resume();
  };
  for (const event of ["pointerdown", "touchstart", "keydown"]) {
    window.addEventListener(event, resume, { capture: true });
  }

  const load = (url) =>
    (state.buffers[url] =
      state.buffers[url] ||
      fetch(url)
        .then((response) => response.arrayBuffer())
        .then((data) => ctx.decodeAudioData(data)));

  app.ports.playSound?.subscribe(({ url, volume }) => {
    // start loading even when we can't play, so the next one is ready
    const buffer = load(url);
    if (state.muted || ctx.state !== "running") return;
    buffer
      .then((decoded) => {
        const source = ctx.createBufferSource();
        source.buffer = decoded;
        const gain = ctx.createGain();
        gain.gain.value = volume;
        source.connect(gain).connect(ctx.destination);
        source.start();
      })
      .catch((error) => console.warn("Couldn't play", url, error));
  });

  app.ports.setMuted?.subscribe((muted) => {
    state.muted = muted;
    try {
      localStorage.setItem("muted", muted ? "true" : "false");
    } catch (e) {}
  });

  // restore the saved setting
  app.ports.getMuted?.subscribe(() => {
    let saved = false;
    try {
      saved = localStorage.getItem("muted") === "true";
    } catch (e) {}
    state.muted = saved;
    // answering right away, while Elm is still handling the update that asked,
    // can get the answer lost, so wait a moment
    setTimeout(() => app.ports.loadedMuted?.send(saved), 0);
  });
};
