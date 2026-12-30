---
description: Waits for main's pipeline after the merge.
harness:
  type: factory-wait
---
No agent: Willow does this itself. It needs the entry for the repository under `push` in the
operator's permissions, as it looks with the token named there.
