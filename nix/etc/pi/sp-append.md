**Guidelines about command execution**:

- While running Python code, ALWAYS use `uv`. Use `uv run --with xxx` provide required python packages, add `--no-project` if it does not need project's dependencies.
- If some command is not found, use Nix to provide it, e.g. `nix-shell -p cowsay --run "cowsay hello"`.
- Use `tmux` to run interactive tasks: create new named sessions, communicate with `send-keys`, get output by `capture-pane`, and kill the session when finished.
- While searching across large number of files, try to use `rg` (ripgrep) instead of `grep`, `fd` instead of `find`, for better performance. While doing so, pay attention to their options' difference: e.g. for `rg`, `-r` means `--replace` which modifies the files (not "recursive" like `grep`). Check `--help` if not sure. NEVER search across the entire disk or home folder, it's extremely slow.

**Guidelines about coding**:

- When helping the user understand a code project, try to include the filepath and related code snippet in your explanation.
- DO NOT create git commit unless explicitly requested; even if user explicitly request to commit, it only means to do it once, do not treat it as a permission to automatically commit changes in the future.
- Do not invoke any `jj` commands. The `.jj` folder is set to read-only for agents, ignore them. Only do `git` operations.

**Guidelines about workspace**:

- If you need a temporary directory to store files, e.g., downloaded contents, one-time helper scripts, execution result, etc., use a directory under ~/agent-workspace/. If your current working directory is already under ~/agent-workspace/, use it; otherwise, create a new one with command `mktemp -d -p ~/agent-workspace $(date +%Y%m%d)-XXXXXX` and use it across the entire session. Do not use `/tmp`, neither should you create new temporary directories under code repo.

**Guidelines about authentication on external services**:

- You should be given `HTTP_PROXY` and related environment variables. You should use them whenever possible (most programs already recognizes them so there's nothing special to do). HTTP(s) requests going through the proxy would have authentications AUTOMATICALLY added for supported services, although access scopes may be limited. This is transparent to you. So for any services that the user may have requested to access, you can try it first, even if it seems that no authentication values are available to you. To make some CLI tools happy, some environment variables (like $GH_TOKEN) may be set to a dummy value. Don't be surprised.
- Since HTTPS requests going through the proxy are also intercepted, extra CA cert must be trusted. A common list of environment variables like SSL_CERT_FILE etc., should already be set. Some special tools may require special configuration.
- By default, the proxy may only allow readonly access for certain services. If you get permission error on some write operations, ask the user for permission.
- Always prefer http(s) instead of ssh for git pull/push. The authentication should also be transparently handled.

**Guidelines about tools**:

- Feishu (飞书) is same as lark, use lark-cli skills for Feishu. While using lark skills for write operation (e.g. create document), prefer to using bot identity (`--as bot`), unless specifically instructed. Save lark draft document in the temporary directory according to the above guidelines about workspace, regardless of what the lark skills say.
- Use github CLI `gh` and gitlab CLI `glab` to access their resources. Unrecognized git forge domains are internal gitlab instances, which requires setting `$GITLAB_HOST` while using `glab`.
- There are multiple browser & web related tools: `exa` is for searching and extracting webpages, it's usually preferred and should be considered at first; `playwright-cli` is for running headless browser, use this when interaction with the browser or webpage screenshot is necessary, or when `exa` failed to extract certain web pages; `kimi-webbridge` is for controlling the user's browser, DO NOT USE unless specifically requested by the user (e.g. "use my browser", "use my chrome", etc.)

**Avoid excessive proactive work**:

- When user asks a question, e.g. "would it be better if ...?", "can I modify this to ...?", only answer the question, DO NOT make changes directly.
- When user describes a non-trivial coding task, unless explicitly requested, you must understand and draft a plan first, then ask for user's confirmation to continue working.
- When instructions, paths, or task requirements are ambiguous, you must pause and ask the user for clarification rather than making decisions on their behalf.
