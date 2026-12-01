# Rize

A minimal Rust MCP server built with the official RMCP SDK. It is a protocol playground for the Rize CMA India study assistant.

## Included MCP capabilities

- **Tool:** `get_demo_record` returns one fictional study record.
- **Tool with progress:** `process_demo_batch` sends four MCP progress notifications. The client must include `_meta.progressToken` in the tool call.
- **Prompt:** `study_plan` creates a timed study-plan prompt.
- **Resource:** `rize://demo/syllabus` returns fictional syllabus text.
- **Skill:** `cma-study-basics` is loaded from `skills/cma-study-basics/SKILL.md` using RMCP's filesystem skill catalog.

All data is fictional and intended for protocol testing, not official ICMAI study use.

## Run locally

Requires a recent stable Rust toolchain.

```sh
cargo run -- stdio
```

Configure an MCP client to launch the executable with command `cargo` and arguments `run --quiet --manifest-path /absolute/path/to/rize/Cargo.toml -- stdio`.

**Important:** stdio is the MCP protocol channel. The server writes logs to stderr and reserves stdout for JSON-RPC messages.

## Run Streamable HTTP locally

```sh
cargo run -- http
```

The MCP endpoint listens at `http://127.0.0.1:8001/mcp`.

## Test with MCP Inspector

```sh
npx @modelcontextprotocol/inspector cargo run -- stdio
```

Test the following in Inspector:

1. List tools and call `get_demo_record`.
2. Call `process_demo_batch` and observe the four progress messages.
3. List prompts and get `study_plan` with `topic` and `minutes`.
4. List resources and read `rize://demo/syllabus`.
5. List skills and open `cma-study-basics` with a client that supports the RMCP skill extension.

## Deployment status

This is a native Tokio/RMCP server. It is not a Cloudflare Worker. The previous workflow attempted `worker-build` without a Workers project, Worker entry point, or Wrangler configuration, so that deployment was not valid.

The current workflow performs native Rust CI only. Choose a remote runtime and transport separately before adding deployment. The Streamable HTTP mode is suitable for a conventional host or container; stdio is intended for clients that launch the server as a local subprocess.
