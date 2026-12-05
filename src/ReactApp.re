[%%mel.raw {|import "./app.css"|}];

let str = React.string;
let arr = React.array;

module Guess = {
  type t = {
    soundSame: bool,
    positionSame: bool,
  };
};

module Letters = {
  type t = string;
  let letters = [|"A", "I", "O", "U", "H", "R", "W", "Y", "X"|];
};

module Params = {};

module GameSettings = {
  type t = {
    n: int,
    turns: int,
    delay: int,
  };
  let make = (~n, ~turns, ~delay, ()) => {
    {
      n,
      turns,
      delay,
    };
  };
  let getInt = (params, ~name, ~default, ~min) =>
    URLSearchParams.get(params, ~name)
    ->Option.bind(int_of_string_opt)
    |> Option.value(~default)
    |> max(min);
  let ofParams = params => {
    let n = getInt(params, ~name="n", ~default=3, ~min=1);
    let turns = getInt(params, ~name="turns", ~default=10, ~min=1);
    let delay = getInt(params, ~name="delay", ~default=3000, ~min=100);
    make(~n, ~turns, ~delay, ());
  };
};

module Positions = {
  type t = (int, int);
  let positions =
    Array.init(
      9,
      i => {
        let row = i / 3;
        let col = i mod 3;
        (row, col);
      },
    );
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
  let make = (~side, ~selected) => {
    let className = "grid grid-" ++ (side |> Int.to_string);
    <div className>
      {Array.init(
         side * side,
         x => {
           let row = x / side;
           let col = x mod side;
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

module Context = {
  module Make = (S: {
                   type t;
                   let default: t;
                 }) => {
    let context = React.createContext(S.default);
    include React.Context;

    let make = React.Context.provider(context);

    let useContext = () => {
      React.useContext(context);
    };
  };
};

module StateContext = {
  module Make = (S: {
                   type t;
                   let default: t;
                 }) =>
    Context.Make({
      type t = (S.t, (S.t => S.t) => unit);
      let default = (S.default, _ => ());
    });
};

module SoundContext =
  Context.Make({
    type t = Js.Dict.t(Howl.t);
    let default =
      Letters.letters
      |> Array.map(x => (x, Howl.make({ src: [|x ++ ".wav"|] })))
      |> Js.Dict.fromArray;
  });

module CenteredBox = {
  [@react.component]
  let make = (~children) =>
    <div className="centering-container">
      <div className="centered-div"> children </div>
    </div>;
};

module Question = {
  type t = {
    sound: Letters.t,
    position: Positions.t,
  };
};
let makeQuiz =
    (
      ~repeatProbability=1.0 -. 1.0 /. Js.Math.sqrt(2.0),
      ~turns,
      ~nBack,
      items,
    ) => {
  let nItems = Js.Array.length(items);
  let stop = turns + nBack;
  let result = Array.init(stop, _ => {items[Js.Math.random_int(0, nItems)]});
  let rec f = i =>
    if (i == stop) {
      ();
    } else {
      if (i < nBack) {
        ();
      } else {
        let back = result[i - nBack];
        if (Js.Math.random() < repeatProbability) {
          result[i] = back;
        } else {
          let rec g = () =>
            if (result[i] == back) {
              result[i] = items[Js.Math.random_int(0, nItems)];
              g();
            } else {
              ();
            };
          g();
        };
      };
      f(i + 1);
    };
  f(0);
  result;
};

module Buttons = {
  [@react.component]
  let make = (~onClickSound, ~onClickPosition) => {
    React.useEffect0(() => {
      let target = Webapi.Dom.Window.asEventTarget(Webapi.Dom.window);
      let handler = event => {
        switch (event |> Webapi.Dom.KeyboardEvent.key) {
        | "a"
        | "s"
        | "d"
        | "f"
        | "g" => onClickPosition()
        | "h"
        | "j"
        | "k"
        | "l"
        | ";" => onClickSound()
        | _ => ()
        };
      };
      target |> Webapi.Dom.EventTarget.addKeyUpEventListener(handler);

      Some(
        () =>
          target |> Webapi.Dom.EventTarget.removeKeyUpEventListener(handler),
      );
    });
    <div id="buttons-container">
      <div className="button-wrapper">
        <button onClick={_ => onClickPosition()}>
          {"Position (asdf)" |> str}
        </button>
      </div>
      <div className="button-wrapper">
        <button onClick={_ => onClickSound()}>
          {"Sound (jkl;)" |> str}
        </button>
      </div>
    </div>;
  };
};

module PathContext =
  Context.Make({
    type t = list(string);
    let default = [];
  });

module AnchorContext =
  Context.Make({
    type t = string;
    let default = "";
  });

module ParamsContext =
  Context.Make({
    type t = URLSearchParams.t;
    let default = URLSearchParams.make("");
  });

module Title = {
  [@react.component]
  let make = (~n, ~turns) => {
    <h1>
      {["N = ", string_of_int(n), " Turns = ", string_of_int(turns)]
       |> StringLabels.concat(~sep="")
       |> str}
    </h1>;
  };
};

module GamePlayScreen = {
  module State = {
    type t =
      | WaitingForStart
      | Countdown(int)
      | Start
      | Gap
      | Playing
      | Done;
  };

  [@react.component]
  let make = () => {
    let settings = ParamsContext.useContext() |> GameSettings.ofParams;
    let sounds = SoundContext.useContext();
    let (quiz, setQuiz) = React.useState(() => [||]);
    let (guesses, setGuesses) = React.useState(() => []);

    let (turn, setTurn) = React.useState(() => 0);
    let (soundSame, setSoundSame) = React.useState(() => false);
    let (positionSame, setPositionSame) = React.useState(() => false);
    let (animationState, setAnimationState) =
      React.useState(() => {State.WaitingForStart});

    let countdownDelay = 1000;
    let startDelay = 3000;
    let playDelay = settings.delay;
    let gapDelay = 500;

    let (selectedPosition, setSelectedPosition) = React.useState(() => None);
    let () =
      React.useEffect2(
        () => {
          switch (animationState) {
          | WaitingForStart => None
          | Countdown(n) =>
            n == 0 ? Tones.beep() : Tones.tick();
            let nextState =
              switch (n) {
              | 0 => State.Start
              | _ => Countdown(n - 1)
              };
            let timerId =
              Js.Global.setTimeout(countdownDelay, ~f=() => {
                setAnimationState(_ => nextState)
              });
            Some(() => Js.Global.clearTimeout(timerId));
          | Start =>
            setQuiz(_ =>
              ArrayLabels.map2(
                ~f=
                  (position, sound) =>
                    Question.{
                      position,
                      sound,
                    },
                makeQuiz(
                  ~turns=settings.turns,
                  ~nBack=settings.n,
                  Positions.positions,
                ),
                makeQuiz(
                  ~turns=settings.turns,
                  ~nBack=settings.n,
                  Letters.letters,
                ),
              )
            );
            let timerId =
              Js.Global.setTimeout(startDelay, ~f=() => {
                setAnimationState(_ => Playing)
              });
            Some(() => Js.Global.clearTimeout(timerId));
          | Gap =>
            setSelectedPosition(_ => None);
            let nextTurn = turn + 1;
            let timerId =
              Js.Global.setTimeout(
                gapDelay,
                ~f=() => {
                  setTurn(t => t + 1);
                  setAnimationState(_ =>
                    if (nextTurn < settings.turns + settings.n) {
                      Playing;
                    } else {
                      Done;
                    }
                  );
                  if (turn >= settings.n) {
                    setGuesses(xs => {
                      let x: Guess.t = {
                        soundSame,
                        positionSame,
                      };
                      [x, ...xs];
                    });
                  };
                  setSoundSame(_ => {false});
                  setPositionSame(_ => {false});
                },
              );
            Some(() => Js.Global.clearTimeout(timerId));
          | Playing =>
            let { position, sound }: Question.t = quiz[turn];
            setSelectedPosition(_ => Some(position));

            switch (sound |> Js.Dict.get(sounds)) {
            | Some(letter) => letter |> Howl.play
            | None => Js.Exn.raiseError("no letter")
            };
            let timerId =
              Js.Global.setTimeout(playDelay, ~f=() => {
                setAnimationState(_ => Gap)
              });
            Some(() => Js.Global.clearTimeout(timerId));
          | Done =>
            let params = URLSearchParams.make("");
            let quizParam =
              quiz
              |> Array.map(({ position, sound }: Question.t) => {
                   let (x, y) = position;
                   (x |> string_of_int) ++ (y |> string_of_int) ++ sound;
                 })
              |> Array.to_list
              |> StringLabels.concat(~sep="");
            params |> URLSearchParams.set(~name="quiz", ~value=quizParam);

            let guessesParam =
              guesses
              |> List.rev_map((guess: Guess.t) => {
                   switch (guess) {
                   | { positionSame: false, soundSame: false } => "0"
                   | { positionSame: false, soundSame: true } => "1"
                   | { positionSame: true, soundSame: false } => "2"
                   | { positionSame: true, soundSame: true } => "3"
                   }
                 })
              |> StringLabels.concat(~sep="");
            params
            |> URLSearchParams.set(~name="guesses", ~value=guessesParam);

            params
            |> URLSearchParams.set(
                 ~name="n",
                 ~value={
                   settings.n |> string_of_int;
                 },
               );
            params
            |> URLSearchParams.set(
                 ~name="turns",
                 ~value={
                   settings.turns |> string_of_int;
                 },
               );
            params
            |> URLSearchParams.set(
                 ~name="delay",
                 ~value=settings.delay |> string_of_int,
               );
            ReasonReactRouter.push(
              "/results?" ++ (params |> URLSearchParams.toString),
            );
            None;
          }
        },
        (turn, animationState),
      );

    <CenteredBox>
      <Title n={settings.n} turns={settings.turns} />
      <Grid side=3 selected=selectedPosition />
      {switch (animationState) {
       | WaitingForStart =>
         <button
           onClick={_ => {
             Tones.unlock();
             setAnimationState(_ => Countdown(3));
           }}>
           {"Begin" |> str}
         </button>
       | Countdown(n) => n |> string_of_int |> str
       | _ =>
         <Buttons
           onClickPosition={() => setPositionSame(x => {!x})}
           onClickSound={() => setSoundSame(x => {!x})}
         />
       }}
    </CenteredBox>;
  };
};

module NotFound = {
  [@react.component]
  let make = () => {
    <p> {"Not Found" |> str} </p>;
  };
};

module SettingsForm = {
  [@react.component]
  let make = () => {
    let settings = ParamsContext.useContext() |> GameSettings.ofParams;
    let field = (~name, ~label, ~min, ~value) =>
      <div className="form-row">
        <label htmlFor=name> {label |> str} </label>
        <input
          id=name
          name
          type_="number"
          min
          required=true
          defaultValue={value |> string_of_int}
        />
      </div>;
    <CenteredBox>
      <h1> {"Dual N-Back" |> str} </h1>
      <form className="settings" action="/play" method="get">
        {field(~name="n", ~label="N", ~min="1", ~value=settings.n)}
        {field(
           ~name="turns",
           ~label="Turns",
           ~min="1",
           ~value=settings.turns,
         )}
        {field(
           ~name="delay",
           ~label="Delay (ms)",
           ~min="100",
           ~value=settings.delay,
         )}
        <button type_="submit"> {"Play" |> str} </button>
      </form>
    </CenteredBox>;
  };
};

let checkMark = (yes, no, trueAnswer, guessCorrect) =>
  switch (trueAnswer, guessCorrect) {
  | (true, true) => yes |> str
  | (true, false) => React.null
  | (false, true) => React.null
  | (false, false) => no |> str
  };

module Correction = {
  type t = {
    nBackSoundHit: bool,
    nBackPositionHit: bool,
    soundGuessCorrect: bool,
    positionGuessCorrect: bool,
  };
};

module ResultsPage = {
  [@react.component]
  let make = () => {
    let params = ParamsContext.useContext();
    let settings = params |> GameSettings.ofParams;
    let quiz =
      switch (params |> URLSearchParams.get(~name="quiz")) {
      | None => Js.Exn.raiseError("no quiz")
      | Some(q) =>
        ArrayLabels.init(
          (q |> String.length) / 3,
          ~f=i => {
            let x =
              q |> StringLabels.sub(~pos=3 * i, ~len=1) |> int_of_string;
            let y =
              q |> StringLabels.sub(~pos=3 * i + 1, ~len=1) |> int_of_string;
            let letter = q |> StringLabels.sub(~pos=3 * i + 2, ~len=1);
            ((x, y), letter);
          },
        )
      };
    let guesses =
      switch (params |> URLSearchParams.get(~name="guesses")) {
      | None => Js.Exn.raiseError("no guesses")
      | Some(guesses) =>
        ArrayLabels.init(guesses |> String.length, ~f=i => {
          Guess.(
            switch (StringLabels.get(guesses, i)) {
            | '0' => {
                positionSame: false,
                soundSame: false,
              }
            | '1' => {
                positionSame: false,
                soundSame: true,
              }
            | '2' => {
                positionSame: true,
                soundSame: false,
              }
            | '3' => {
                positionSame: true,
                soundSame: true,
              }
            | _ => Js.Exn.raiseError("invalid guesses " ++ guesses)
            }
          )
        })
      };

    let n = settings.n;

    if (guesses |> Array.length != (quiz |> Array.length) - n) {
      Js.Exn.raiseError("invalid length");
    };

    let corrections =
      ArrayLabels.init(
        guesses |> Array.length,
        ~f=i => {
          open Guess;
          let { positionSame, soundSame } = guesses[i];
          let (a, b) = quiz[i];
          let (c, d) = quiz[i + n];
          let (a1, a2) = (a == c, b == d);
          Correction.{
            nBackPositionHit: a == c,
            nBackSoundHit: b == d,
            positionGuessCorrect: positionSame == a1,
            soundGuessCorrect: soundSame == a2,
          };
        },
      );

    let (positionSum, letterSum) =
      corrections
      |> ArrayLabels.fold_left(
           ~f=
             ((a, b), correction: Correction.t) =>
               (
                 a
                 + (
                   if (correction.positionGuessCorrect) {
                     1;
                   } else {
                     0;
                   }
                 ),
                 b
                 + (
                   if (correction.soundGuessCorrect) {
                     1;
                   } else {
                     0;
                   }
                 ),
               ),
           ~init=(0, 0),
         );

    let checkMark = checkMark({js|✅|js}, {js|❌|js});
    <div>
      <table className="results">
        <thead>
          <tr>
            <th> {"Turn" |> str} </th>
            <th> {"Position" |> str} </th>
            <th> {"Letter" |> str} </th>
            <th> {"Position Guess" |> str} </th>
            <th> {"Letter Guess" |> str} </th>
          </tr>
        </thead>
        <tbody>
          {quiz
           |> Array.mapi((i, item) => {
                let ((x, y), letter) = item;
                let nBack =
                  if (i >= n) {
                    Some(quiz[i - n]);
                  } else {
                    None;
                  };

                let (positionSame, letterSame) =
                  switch (nBack) {
                  | None => (false, false)
                  | Some((p, l)) => (p == (x, y), l == letter)
                  };

                let x = string_of_int(x);
                let y = string_of_int(y);
                let correction: option(Correction.t) =
                  if (i >= n) {
                    Some(corrections[i - n]);
                  } else {
                    None;
                  };
                let (positionCorrectClassName, soundCorrectClassName) =
                  correction
                  |> Option.map((c: Correction.t) =>
                       (
                         if (c.positionGuessCorrect) {
                           " correct-true";
                         } else {
                           " correct-false";
                         },
                         if (c.soundGuessCorrect) {
                           " correct-true";
                         } else {
                           " correct-false";
                         },
                       )
                     )
                  |> Option.value(
                       ~default=(
                         " correct-irrelevant",
                         " correct-irrelevant",
                       ),
                     );
                <tr
                  key={i |> string_of_int}
                  className={
                              if (i >= n) {
                                "enabled";
                              } else {
                                "disabled";
                              }
                            }>
                  <td>
                    {if (i < n) {
                       React.null;
                     } else {
                       i - n |> React.int;
                     }}
                  </td>
                  <td
                    className={
                      "position same-"
                      ++ string_of_bool(positionSame)
                      ++ positionCorrectClassName
                    }>
                    {["(", x, ", ", y, ")"]
                     |> StringLabels.concat(~sep="")
                     |> str}
                  </td>
                  <td
                    className={
                      "letter same-"
                      ++ string_of_bool(letterSame)
                      ++ " correct-"
                      ++ soundCorrectClassName
                    }>
                    {letter |> str}
                  </td>
                  {if (i >= n) {
                     let correction = corrections[i - n];
                     <>
                       <td className="position-guess">
                         {checkMark(
                            positionSame,
                            correction.positionGuessCorrect,
                          )}
                       </td>
                       <td className="letter-guess">
                         {checkMark(letterSame, correction.soundGuessCorrect)}
                       </td>
                     </>;
                   } else {
                     React.null;
                   }}
                </tr>;
              })
           |> arr}
        </tbody>
        <tfoot>
          <tr>
            <th colSpan=3> {"Sum" |> str} </th>
            <th> {positionSum |> React.int} </th>
            <th> {letterSum |> React.int} </th>
          </tr>
        </tfoot>
      </table>
      <a
        href={
          "/?"
          ++ (
            [
              ("n", n),
              ("turns", settings.turns),
              ("delay", settings.delay),
            ]
            |> List.map(((k, v)) => k ++ "=" ++ string_of_int(v))
            |> StringLabels.concat(~sep="&")
          )
        }>
        {"Play again" |> str}
      </a>
    </div>;
  };
};

module App = {
  [@react.component]
  let make = () => {
    let url = ReasonReactRouter.useUrl();

    <PathContext value={url.path}>
      <AnchorContext value={url.hash}>
        <ParamsContext value={url.search |> URLSearchParams.make}>
          {switch (url.path) {
           | [] => <SettingsForm />
           | ["play"] => <GamePlayScreen />
           | ["results"] => <ResultsPage />
           | _ => <NotFound />
           }}
        </ParamsContext>
      </AnchorContext>
    </PathContext>;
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
