[%%mel.raw {|import "./app.css"|}];

let str = React.string;
let arr = React.array;

module Params = {
  let n = params =>
    URLSearchParams.get(params, "n")->Option.bind(int_of_string_opt)
    |> Option.value(~default=3);
  let turns = params =>
    URLSearchParams.get(params, "turns")->Option.bind(int_of_string_opt)
    |> Option.value(~default=23);
};

module Letters = {
  let letters = [|"A", "I", "O", "U", "H", "R", "W", "Y", "X"|];
};

module Positions = {
  let encode = ((a, b)) => string_of_int(a) ++ string_of_int(b);
  let decode = s => {
    (
      s |> StringLabels.sub(~pos=0, ~len=1),
      s |> StringLabels.sub(~pos=1, ~len=1),
    );
  };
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
  let make = (~setPositionFlagged, ~setSoundFlagged) => {
    <div id="buttons-container">
      <div className="button-wrapper">
        <button onClick={_ => {setSoundFlagged(b => !b)}}>
          {"Sound" |> str}
        </button>
      </div>
      <div className="button-wrapper">
        <button onClick={_ => {setPositionFlagged(b => !b)}}>
          {"Position" |> str}
        </button>
      </div>
    </div>;
  };
};

module SearchParamsContext =
  Context.Make({
    type t = URLSearchParams.t;
    let default = URLSearchParams.make("");
  });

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
    let params = SearchParamsContext.useContext();
    let turns = Params.turns(params);
    let n = Params.n(params);
    let sounds = React.useContext(SoundContext.context);
    let (letterQuiz, _) =
      React.useState(() => makeQuiz(~length=turns, Letters.letters));
    let (positionQuiz, _) =
      React.useState(() => makeQuiz(~length=turns, Positions.positions));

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
                    if (nextTurn < turns) {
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
            let letter = letterQuiz[turn];
            setSelectedPosition(_ => Some(positionQuiz[turn]));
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
            params
            |> URLSearchParams.set(
                 ~name="letters",
                 ~value=
                   letterQuiz |> Array.to_list |> StringLabels.concat(~sep=""),
               );

            params
            |> URLSearchParams.set(
                 ~name="guesses",
                 ~value=
                   guesses
                   |> List.rev_map(
                        fun
                        | (false, false) => "0"
                        | (false, true) => "1"
                        | (true, false) => "2"
                        | (true, true) => "3",
                      )
                   |> StringLabels.concat(~sep=""),
               );

            positionQuiz
            |> ArrayLabels.iter(~f=p => {
                 params
                 |> URLSearchParams.append(
                      ~name="p",
                      ~value=p |> Positions.encode,
                    )
               });

            ReasonReactRouter.push(
              "/results?" ++ (params |> URLSearchParams.toString),
            );
            None;
          }
        },
        (turn, animationState),
      );

    <CenteredBox>
      <Grid n selected=selectedPosition />
      {switch (animationState) {
       | WaitingForStart =>
         <button onClick={_ => {setAnimationState(_ => Countdown(3))}} />
       | Countdown(n) => n |> string_of_int |> str
       | _ => <Buttons setPositionFlagged setSoundFlagged />
       }}
    </CenteredBox>;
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

module App = {
  [@react.component]
  let make = () => {
    let url = ReasonReactRouter.useUrl();
    let params = url.search |> URLSearchParams.make;

    <SearchParamsContext value=params>
      <PathContext value={url.path}>
        <AnchorContext value={url.hash}>
          {switch (url.path) {
           | ["play"] => <div> <GamePlayScreen /> </div>
           | _ => <NotFound />
           }}
        </AnchorContext>
      </PathContext>
    </SearchParamsContext>;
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
