---
name: jj-workspace
description: Create an ephemeral Jujutsu (jj) workspace, do work in it, and delete it when finished. Invoke explicitly with /jj-workspace.
disable-model-invocation: true
---

# Ephemeral Jujutsu Workspace

Create an ephemeral `jj` workspace in a temporary directory, perform the requested work there, and clean it up at the end.

## Steps

1. **Verify repository**: Run `jj root` in the current directory. If not inside a Jujutsu repository, inform the user and stop.
2. **Create an ephemeral workspace**:
   - Do not ask the user for a destination path.
   - Create the workspace inside your scratch directory (`<Artifact Directory Path>/scratch/jj-workspace-<suffix>`).
   - Use a unique name (e.g., `jj-ws-<suffix>`, or a user-provided name if given) as the workspace name.
   - Run `jj workspace add <workspace-dir> --name <name>` (include `-r <rev>` if a base revision was specified).
3. **Perform the work**:
   - Execute the user's requested task inside `<workspace-dir>`.
   - Ensure any changes you want to keep are recorded in `jj` (e.g., via `jj describe` / `jj commit` or verifying `jj status` in `<workspace-dir>`).
4. **Clean up at the end**:
   - Run `jj workspace forget <name>` from the main repository.
   - Remove the workspace directory with `rm -rf <workspace-dir>`.
