---
name: github-mcp
description: "Use for ANY GitHub read or search: repo stars, pushes, releases, files, directories, README, commits, issues, PRs, code search, repo search. Routes to the GitHub MCP server's tools instead of `gh` or curl in a shell."
---

# GitHub via MCP

For GitHub work, call the `github` MCP server's tools. Do not run `gh api`, `gh search`, `gh repo` or curl in a shell for things these tools cover.

Tool names vary by agent (for example `mcp__github__get_file_contents` or `github__get_file_contents`). Use the `github` server's tool with the same base name. If tool schemas are deferred or hidden, load them with your agent's tool-search or MCP-discovery step before calling.

| Need | Tool |
|---|---|
| File contents, README, directory listing | `get_file_contents` |
| Find repos, with stars and push date | `search_repositories` |
| Find code | `search_code` |
| Commits, branches, tags, releases | `list_commits`, `list_branches`, `list_tags`, `list_releases`, `get_latest_release` |
| Issues and PRs | `search_issues`, `issue_read`, `list_pull_requests`, `pull_request_read` |

Repo facts such as stars and last push: `search_repositories` with query `repo:owner/name`.

Use `gh` in a shell only for what the MCP lacks, such as star lists (GraphQL).
