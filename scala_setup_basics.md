# Scala Setup Basics

### install scala-cli using brew
`brew install scala-cli`

### upgrade scala-cli using brew
`brew upgrade scala-cli`

### check scala-cli version
`scala-cli version`

### locate scala-cli binary
`which scala-cli`

### install Metals
In the VS Code extensions marketplace, find and install **Scala (Metals)**

### setup build with scala-cli
`scala-cli setup-ide .`

### import build with Metals
1. `Cmd+Shift+P` -> `Metals: Import build`

### reset tooling in case of weird Metals issues
1. `rm -rf .bsp .metals .bloop .scala-build`
2. `scala-cli setup-ide .`
3. `Cmd+Shift+P` -> `Metals: Restart server`
4. `Cmd+Shift+P` -> `Metals: Import build`

### run Scala program
`scala-cli run <my-program>.scala`