---
description: Merges the pull request.
harness:
  type: factory-merge
---
No agent: Willow does this itself. It needs `merge` in the entry for the repository under `push` in the
operator's permissions. Without that, a person merges, and Willow waits for it.
