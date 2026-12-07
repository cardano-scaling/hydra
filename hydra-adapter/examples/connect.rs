use futures_util::StreamExt;
use hydra_adapter::{HydraClient, HydraConfig, ServerMessage};
use std::time::Duration;
use tokio::time::timeout;
use tokio_tungstenite::tungstenite::Message;

#[tokio::main]
async fn main() {
    let config = HydraConfig {
        node_url: "http://13.37.150.125:4001".to_owned(),
    };

    let client = HydraClient::new(config).expect("Invalid configuration");
    let mut socket = client.connect().await.expect("Connection failed");
    match timeout(Duration::from_secs(10), socket.next()).await {
        Ok(Some(Ok(Message::Text(text)))) => {
            let message: ServerMessage =
                serde_json::from_str(text.as_str()).expect("Invalid Hydra message");

            println!("Decoded: {message:#?}");
        }
        Ok(Some(Ok(other))) => {
            println!("Received a non-text message: {other:?}");
        }
        Ok(Some(Err(err))) => panic!("WebSocket read failed: {err}"),
        Ok(None) => panic!("Connection ended before a message arrived"),
        Err(_) => panic!("Timed out waiting for a message"),
    }
}
