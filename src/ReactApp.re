[%%mel.raw {|import "./app.css"|}];

let str = React.string;
let arr = React.array;

module Howl = {
  module Options = {
    type t = {src: array(string)};
  };

  type t;

  [@mel.new] [@mel.module "Howler"] external make: Options.t => t = "Howl";
  [@mel.send] external play: t => unit = "play";
  [@mel.send]
  external onEnd: (t, [@mel.as "end"] _, unit => unit) => unit = "on";
};

module Speech = {
  /* Simplest possible bindings for speech synthesis API */

  type utterance;

  [@mel.new]
  external makeUtterance: string => utterance = "SpeechSynthesisUtterance";

  external speak: utterance => unit = "speechSynthesis.speak";
};

module Grid = {
  [@react.component]
  let make = (~n=7, ()) => {
    Array.init(n, i => {
      <div key={(i |> Int.to_string) ++ "-row"}>
        {Array.init(n, i => {
           <span className="n-back" key={(i |> Int.to_string) ++ "-col"}>
             {i |> Int.to_string |> str}
           </span>
         })
         |> arr}
      </div>
    })
    |> arr;
  };
};

module App = {
  module State = {
    type t =
      | Begin
      | Playing;
  };

  [@react.component]
  let make = () => {
    let (state, setState) = React.useState(() => State.Begin);
    let bell = Howl.make({src: [|"bell.wav"|]});
    bell->Howl.onEnd(_ => {Js.Console.log("finished playing")});
    switch (state) {
    | Begin =>
      <button
        onClick={_ => {
          bell |> Howl.play;
          let _ =
            Js.Global.setTimeout(~f=() => {setState(_ => Playing)}, 500);
          ();
        }}>
        {"Begin" |> str}
      </button>
    | Playing => <Grid />
    };
  };
};

module Tmp = {
  let style =
    ReactDOM.Style.make(~fontSize="1.5em", ~display="flex", ~gap="0.5em", ());

  [@react.component]
  let make = () => {
    <div>
      <Grid n=3 />
      {[
         "a",
         "b",
         "c",
         "d",
         "e",
         "f",
         "g",
         "h",
         "i",
         "j",
         "k",
         "l",
         "m",
         "n",
         "o",
         "p",
         "q",
         "r",
         "s",
         "t",
         "u",
         "v",
         "w",
         "x",
         "y",
         "z",
         "Hello " ++ "Andrew" ++ "!",
         "J",
         "ex",
       ]
       |> List.map(text => <div key=text style> {str(text)} </div>)
       |> Array.of_list
       |> arr}
    </div>;
  };
};

let () =
  switch (ReactDOM.querySelector("#root")) {
  | None =>
    Js.Console.error("Failed to start React: couldn't find the #root element")
  | Some(element) =>
    let root = ReactDOM.Client.createRoot(element);
    ReactDOM.Client.render(root, <App />);
  };
