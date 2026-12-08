# Hydra adapter

A Rust client for the Hydra node JSON WebSocket API.

Create a `HydraClient` with an HTTP or HTTPS node URL. `connect().await`
converts that URL to WS or WSS and returns a `HydraConnection`, with a
ten-second deadline for the connection handshake.

`connection.next_message().await` returns a decoded `ServerMessage`, `None`
when the connection closes cleanly, or a `HydraError`. It handles Ping/Pong
control messages and acknowledges a peer close. Callers choose their own
message deadline with `tokio::time::timeout`.

Only `Greetings` is currently modeled. Other JSON tags and malformed JSON
return `InvalidMessage`; binary messages are unsupported. A greeting reports
node state but does not verify the expected Head or confirm a payment.

After reading a greeting, `connection.head_info()` returns the last observed
Head status and optional `HeadId`. The ID is decoded from hex into 28 bytes.
This information is updated while reading messages; it is not a live status check.

The implementation is split into `client`, `connection`, and `types` modules.
Public types remain available from the crate root, such as
`hydra_adapter::HydraClient`.

From the repository's Nix development shell, inside this directory:

```sh
cargo test --locked
cargo clippy --all-targets --locked -- -D warnings
cargo run --example connect
```

The example connects to its configured remote node and prints decoded messages
until the connection closes or an error occurs. Stop it with Ctrl+C. Tests use local WebSocket servers and require no running Hydra node.
