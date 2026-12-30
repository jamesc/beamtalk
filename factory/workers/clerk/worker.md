---
description: Writes to the task's issue in Linear, for tasks that began with the stages before the approvals.
harness:
  type: factory-tracker
---
No agent: Willow does this itself. No stage names this worker any more, as `updateIssue` on a way does the same. A task
keeps the stages that it began with, and the older ones need it. It can go once none of those tasks is open.
