---
description: Pushes the branch, and opens the pull request if there is none yet.
harness:
  type: factory-push
---
No agent: the service does this itself. It needs an entry for the repository under `push` in the
operator's permissions, which also names the token.
