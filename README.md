# myFitnessApp

## Compile
You should have installed one of:
 - GHC with `cassava` and `optparse-applicative`
 - Nix package manager and run `nix develop` before compiling
 
```bash
ghc Main.hs -o myFitnessApp
```

Executables are available in [releases](https://github.com/JanGawronski/myFitnessApp/releases/latest) for [Linux](https://github.com/JanGawronski/myFitnessApp/releases/latest/download/myFitnessApp) and [macOS](https://github.com/JanGawronski/myFitnessApp/releases/latest/download/myFitnessApp-macos). You can also install via Nix flake.

## Run

```bash
./myFitnessApp --help
Usage: myFitnessApp COMMAND

  Food, meal, exercise and weight tracker

Available options:
  -h,--help                Show this help text

Available commands:
  food                     Food-related commands
  exercise                 Exercise-related commands
  weight                   Weight-related commands
```

## Shell completions

Bash:
```bash
source <(./myFitnessApp --bash-completion-script `which ./myFitnessApp`)
```

Zsh:
```zsh
source <(./myFitnessApp --zsh-completion-script `which ./myFitnessApp`)
```

Fish
```fish
./myFitnessApp --fish-completion-script (which ./myFitnessApp) | source
```


## User data
User data is stored at `~/.local/share/myFitnessApp`.
