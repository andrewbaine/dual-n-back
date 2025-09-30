[%%mel.raw {|import "./app.css"|}];

let str = React.string;
let arr = React.array;

module Letters = {
  type t = string;
  let letters = [|"A", "I", "O", "U", "H", "R", "W", "Y", "X"|];
};

module Params = {};

module GameSettings = {
  type t = {
    n: int,
    turns: int,
  };
  let make = (~n=3, ~turns=20, ()) => {
    {
      n,
      turns,
    };
  };
  let ofParams = params => {
    let n = URLSearchParams.get(params, "n")->Option.bind(int_of_string_opt);
    let turns =
      URLSearchParams.get(params, "turns")->Option.bind(int_of_string_opt);

    make(~n?, ~turns?, ());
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

module GuessContext =
  StateContext.Make({
    type t = array((bool, bool));
    let default = [||];
  });

module SettingsContext =
  StateContext.Make({
    type t = GameSettings.t;
    let default = GameSettings.make();
  });

module QuizContext =
  Context.Make({
    type s = array(((int, int), string));
    type t = (s, (s => s) => unit);
    let default = ([||], _ => ());
  });

module SoundContext =
  Context.Make({
    type t = Js.Dict.t(Howl.t);
    let default =
      Letters.letters
      |> Array.map(x => (x, Howl.make({src: [|x ++ ".wav"|]})))
      |> Js.Dict.fromArray;
  });

module CenteredBox = {
  [@react.component]
  let make = (~children) =>
    <div className="centering-container">
      <div className="centered-div"> children </div>
    </div>;
};
let makeQuiz =
    (
      ~repeatProbability=1.0 -. 1.0 /. Js.Math.sqrt(2.0),
      ~nBack=3,
      ~length=22,
      items,
    ) => {
  let nItems = Js.Array.length(items);
  let result =
    Array.init(length, _ => {items[Js.Math.random_int(0, nItems)]});
  let rec f = i =>
    if (i == length) {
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
        | "g" => onClickSound()
        | "h"
        | "j"
        | "k"
        | "l"
        | ";" => onClickPosition()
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
        <button onClick={_ => onClickSound()}> {"Sound" |> str} </button>
      </div>
      <div className="button-wrapper">
        <button onClick={_ => onClickPosition()}> {"Position" |> str} </button>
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
    let guessContext = GuessContext.useContext();
    let (settings, _) = SettingsContext.useContext();
    let sounds = SoundContext.useContext();
    let (quiz, setQuiz) = QuizContext.useContext();

    let (turn, setTurn) = React.useState(() => 0);
    let (guesses, setGuesses) = React.useState(() => []);
    let (soundFlagged, setSoundFlagged) = React.useState(() => false);
    let (positionFlagged, setPositionFlagged) = React.useState(() => false);
    let (animationState, setAnimationState) =
      React.useState(() => {State.WaitingForStart});

    let countdownDelay = 1000;
    let startDelay = 3000;
    let playDelay = 3000;
    let gapDelay = 500;

    let (selectedPosition, setSelectedPosition) = React.useState(() => None);
    let () =
      React.useEffect2(
        () => {
          switch (animationState) {
          | WaitingForStart => None
          | Countdown(n) =>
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
                ~f=(position, letter) => (position, letter),
                makeQuiz(~length=settings.turns, Positions.positions),
                makeQuiz(~length=settings.turns, Letters.letters),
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
                    if (nextTurn < settings.turns) {
                      Playing;
                    } else {
                      Done;
                    }
                  );
                  setGuesses(xs => {
                    let x = (soundFlagged, positionFlagged);
                    [x, ...xs];
                  });
                },
              );
            Some(() => Js.Global.clearTimeout(timerId));
          | Playing =>
            let (position, letter) = quiz[turn];
            setSelectedPosition(_ => Some(position));
            setSoundFlagged(_ => false);
            setPositionFlagged(_ => false);

            switch (letter |> Js.Dict.get(sounds)) {
            | Some(letter) => letter |> Howl.play
            | None => Js.Exn.raiseError("no letter")
            };
            let timerId =
              Js.Global.setTimeout(playDelay, ~f=() => {
                setAnimationState(_ => Gap)
              });
            Some(() => Js.Global.clearTimeout(timerId));
          | Done =>
            let (_, set) = guessContext;
            set(_ => guesses |> List.rev |> Array.of_list);

            ReasonReactRouter.push("/results");
            None;
          }
        },
        (turn, animationState),
      );

    <CenteredBox>
      <Grid n={settings.n} selected=selectedPosition />
      {switch (animationState) {
       | WaitingForStart =>
         <button onClick={_ => {setAnimationState(_ => Countdown(3))}}>
           {"Begin" |> str}
         </button>
       | Countdown(n) => n |> string_of_int |> str
       | _ =>
         <Buttons
           onClickPosition={() => setPositionFlagged(x => !x)}
           onClickSound={() => setSoundFlagged(x => !x)}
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

module ResultsPage = {
  [@react.component]
  let make = () => {
    <p />;
  };
};

module App = {
  [@react.component]
  let make = () => {
    let url = ReasonReactRouter.useUrl();
    let settings =
      React.useState(() =>
        url.search |> URLSearchParams.make |> GameSettings.ofParams
      );
    let quizState = React.useState(() => [||]);

    <SettingsContext value=settings>
      <QuizContext value=quizState>
        <PathContext value={url.path}>
          <AnchorContext value={url.hash}>
            {switch (url.path) {
             | ["play"] => <GamePlayScreen />
             | ["results"] => <ResultsPage />
             | _ => <NotFound />
             }}
          </AnchorContext>
        </PathContext>
      </QuizContext>
    </SettingsContext>;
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
