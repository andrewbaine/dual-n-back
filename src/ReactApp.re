[%%mel.raw {|import "./app.css"|}];

let str = React.string;
let arr = React.array;

module CenteredBox = {
  [@react.component]
  let make = (~children) =>
    <div className="centering-container">
      <div className="centered-div"> children </div>
    </div>;
};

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

module Grid = {
  [@react.component]
  let make = (~n=7, ~selected) => {
    let className = "grid grid-" ++ (n |> Int.to_string);
    <div className>
      {Array.init(
         n * n,
         x => {
           let row = x / n;
           let col = x mod n;
           let selected =
             switch (selected) {
             | None => false
             | Some((i, j)) => row == i && col == j
             };
           <div key={"cell-" ++ (x |> Int.to_string)} className="cell">
             {if (selected) {
                <span id="selected" />;
              } else {
                React.null;
              }}
           </div>;
         },
       )
       |> arr}
    </div>;
  };
};

let randomPosition = () => {
  let side = 3;
  (Js.Math.random_int(0, side), Js.Math.random_int(0, side));
};

let randomLetter = () => {
  let letters = "AIOUHRWYX";
  let index = Js.Math.random_int(0, Js.String.length(letters));
  letters |> StringLabels.sub(~pos=index, ~len=1);
};

let randomLetterExcluding: string => string =
  letter => {
    let rec f = () => {
      let x = randomLetter();
      if (x == letter) {
        f();
      } else {
        x;
      };
    };
    f();
  };

let randomPositionExcluding: ((int, int)) => (int, int) =
  position => {
    let rec f = () => {
      let x = randomPosition();
      if (x == position) {
        f();
      } else {
        x;
      };
    };
    f();
  };

module GamePlayScreen = {
  [@react.component]
  let make = (~turns=10, ~n, ~sounds) => {
    let delay = 100;
    let probability = Js.Math.sqrt(0.5);
    let ((turns, sequence), setState) = React.useState(() => (turns, []));

    let () =
      React.useEffect1(
        () =>
          if (turns > 0) {
            let timerId =
              Js.Global.setTimeout(delay, ~f=() => {
                setState(((turns, sequence)) => {
                  let letterRepeat = Js.Math.random() < probability;
                  let positionRepeat = Js.Math.random() < probability;
                  let seq =
                    switch (n) {
                    | 3 =>
                      switch (sequence) {
                      | []
                      | [_]
                      | [_, _] => [
                          (randomLetter(), randomPosition(), None),
                          ...sequence,
                        ]
                      | [a, b, c, ...rest] =>
                        let (l, p, _) = b;
                        let (letter, position) =
                          switch (letterRepeat, positionRepeat) {
                          | (false, false) => (
                              randomLetterExcluding(l),
                              randomPositionExcluding(p),
                            )
                          | (false, true) => (randomLetterExcluding(l), p)
                          | (true, false) => (l, randomPositionExcluding(p))
                          | (true, true) => (l, p)
                          };
                        [(letter, position, None), a, b, c, ...rest];
                      }
                    | _ => Js.Exn.raiseError("n != 3")
                    };
                  (turns - 1, seq);
                })
              });
            switch (sequence) {
            | [(letter, _, _), ..._] =>
              switch (Js.Dict.get(sounds, letter)) {
              | None => Js.Exn.raiseError("no sound for " ++ letter)
              | Some(sound) => sound |> Howl.play
              }
            | _ => ()
            };
            Some(() => Js.Global.clearTimeout(timerId));
          } else {
            None;
          },
        [|turns|],
      );
    let position =
      switch (sequence) {
      | [] => None
      | [x, ..._] =>
        let (_, position, _) = x;
        Some(position);
      };
    <CenteredBox> <Grid n selected=position /> </CenteredBox>;
  };
};

module GameSettings = {
  type t = {
    gameLength: int,
    numLetters: int,
    side: int,
    n: int,
    duration: int,
  };
};

module NotFound = {
  [@react.component]
  let make = () => {
    <p> {"Not Found" |> str} </p>;
  };
};

module Sound = {
  let letters =
    ["A", "I", "O", "U", "H", "R", "W", "Y", "X"]
    |> List.map(x => (x, Howl.make({src: [|x ++ ".wav"|]})))
    |> Js.Dict.fromList;
};

module App = {
  module State = {
    type t =
      | Begin
      | Playing;
  };

  [@react.component]
  let make = () => {
    let sounds =
      ["A", "I", "O", "U", "H", "R", "W", "Y", "X"]
      |> List.map(x => (x, Howl.make({src: [|x ++ ".wav"|]})))
      |> Js.Dict.fromList;
    let (state, setState) = React.useState(() => State.Begin);
    switch (state) {
    | Begin =>
      <button
        onClick={_ => {
          let _ =
            Js.Global.setTimeout(~f=() => {setState(_ => Playing)}, 500);
          ();
        }}>
        {"Begin" |> str}
      </button>
    | Playing => <div> <GamePlayScreen n=3 sounds /> </div>
    };
  };
};

module Tmp = {
  let style =
    ReactDOM.Style.make(~fontSize="1.5em", ~display="flex", ~gap="0.5em", ());

  [@react.component]
  let make = () => {
    <div>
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
