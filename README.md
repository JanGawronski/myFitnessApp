# myFitnessApp

## Compile
You should have installed one of:
 - GHC with `cassava` and `optparse-applicative`
 - Nix package manager and run `nix develop` before compiling
 
```bash
ghc Main.hs -o myFitnessApp
```

## Run

```bash
./myFitnessApp --help
Usage: myFitnessApp COMMAND

  Food and meal tracker

Available options:
  -h,--help                Show this help text

Available commands:
  add                      Add a food
  log                      Log a meal
  show                     Show summary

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
