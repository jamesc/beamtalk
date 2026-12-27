---
description: Writes to the task's issue in Linear what triage proposed and the owner agreed to, and the plan.
harness:
  type: factory-tracker
---
No agent: the service does this itself. It needs the entry `linear` under `issues` in the operator's
permissions, which names the key and the team.
