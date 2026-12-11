# Use TCC only when not building with -d:release or -d:danger.
# Disable threads for now. Let's finish the serial code first.
when not defined(release) and not defined(danger):
  --cc: tcc
  --threads: off

# Disable annoying warnings that waste my time
switch("hint", "XDeclaredButNotUsed:off")

# begin Nimble config (version 2)
when withDir(thisDir(), system.fileExists("nimble.paths")):
  include "nimble.paths"
# end Nimble config
