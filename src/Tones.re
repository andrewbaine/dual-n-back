/* Synthesized countdown tones using the Web Audio API. */

type context;
type node;
type param;

[@mel.new] external makeContext: unit => context = "AudioContext";
[@mel.get] external currentTime: context => float = "currentTime";
[@mel.get] external destination: context => node = "destination";
[@mel.send] external resume: context => Js.Promise.t(unit) = "resume";
[@mel.send] external createOscillator: context => node = "createOscillator";
[@mel.send] external createGain: context => node = "createGain";
[@mel.set] external setType: (node, string) => unit = "type";
[@mel.get] external frequency: node => param = "frequency";
[@mel.get] external gain: node => param = "gain";
[@mel.send] external connect: (node, node) => unit = "connect";
[@mel.send] external start: (node, float) => unit = "start";
[@mel.send] external stop: (node, float) => unit = "stop";
[@mel.send]
external setValueAtTime: (param, float, float) => unit = "setValueAtTime";
[@mel.send]
external exponentialRampToValueAtTime: (param, float, float) => unit =
  "exponentialRampToValueAtTime";

/* Created lazily: browsers only allow audio after a user gesture. */
let context = ref(None);

let getContext = () =>
  switch (context^) {
  | Some(ctx) => ctx
  | None =>
    let ctx = makeContext();
    context := Some(ctx);
    ctx;
  };

/* Call from a click handler so the context is unlocked before playback. */
let unlock = () => getContext() |> resume |> ignore;

let tone = (~freq, ~duration, ~volume=0.3, ()) => {
  let ctx = getContext();
  let now = ctx->currentTime;
  let osc = ctx->createOscillator;
  let amp = ctx->createGain;
  osc->setType("sine");
  osc->frequency->setValueAtTime(freq, now);
  amp->gain->setValueAtTime(volume, now);
  amp->gain->exponentialRampToValueAtTime(0.0001, now +. duration);
  osc->connect(amp);
  amp->connect(ctx->destination);
  osc->start(now);
  osc->stop(now +. duration);
};

let tick = () => tone(~freq=1000.0, ~duration=0.05, ());
let beep = () => tone(~freq=1500.0, ~duration=0.4, ());
