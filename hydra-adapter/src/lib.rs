use futures_util::{SinkExt, StreamExt};
use serde::Deserialize;
use std::time::Duration;
use tokio::net::TcpStream;
use tokio::time::timeout;
use tokio_tungstenite::tungstenite::Message;
use tokio_tungstenite::{MaybeTlsStream, WebSocketStream, connect_async};
use url::Url;

pub struct HydraConfig {
    pub node_url: String,
}

pub struct HydraClient {
    config: HydraConfig,
}

#[derive(Debug)]
pub enum HydraError {
    InvalidUrl(url::ParseError),
    UnsupportedScheme(String),
    Websocket(String),
    ConnectionTimeout,
    InvalidMessage(serde_json::Error),
    UnsupportedMessage(&'static str),
}

#[derive(Debug, Deserialize, PartialEq, Eq)]
pub enum HeadStatus {
    Idle,
    Open,
    Closed,
    FanoutPossible,
    FanningOut,
}

pub type HydraSocket = WebSocketStream<MaybeTlsStream<TcpStream>>;

pub struct HydraConnection {
    socket: HydraSocket,
}

#[derive(Debug, Deserialize)]
#[serde(tag = "tag", rename_all_fields = "camelCase")]
pub enum ServerMessage {
    Greetings {
        head_status: HeadStatus,
        hydra_head_id: Option<String>,
        hydra_node_version: String,
    },
}

impl HydraClient {
    pub fn new(config: HydraConfig) -> Result<Self, HydraError> {
        match Url::parse(&config.node_url) {
            Ok(url) => {
                let valid_schemes = ["http", "https"];
                if !valid_schemes.contains(&url.scheme()) {
                    return Err(HydraError::UnsupportedScheme(url.scheme().to_owned()));
                }

                Ok(HydraClient {
                    config: HydraConfig {
                        node_url: url.to_string(),
                    },
                })
            }

            Err(err) => Err(HydraError::InvalidUrl(err)),
        }
    }

    pub async fn connect(&self) -> Result<HydraConnection, HydraError> {
        let mut url = Url::parse(&self.config.node_url).map_err(HydraError::InvalidUrl)?;
        let scheme = match url.scheme() {
            "http" => "ws",
            "https" => "wss",
            other => return Err(HydraError::UnsupportedScheme(other.to_owned())),
        };

        url.set_scheme(scheme)
            .map_err(|_| HydraError::UnsupportedScheme(scheme.to_owned()))?;

        let connection_result = timeout(Duration::from_secs(10), connect_async(url.as_str())).await;

        match connection_result {
            Ok(Ok((socket, _))) => Ok(HydraConnection { socket }),
            Ok(Err(err)) => Err(HydraError::Websocket(err.to_string())),
            Err(_) => Err(HydraError::ConnectionTimeout),
        }
    }
}

impl HydraConnection {
    /// Read the next supported Hydra message, or None when the connection closes.
    /// Callers can wrap this operation in a timeout appropriate to their workflow.
    pub async fn next_message(&mut self) -> Result<Option<ServerMessage>, HydraError> {
        loop {
            match self.socket.next().await {
                Some(Ok(Message::Text(text))) => {
                    let message =
                        serde_json::from_str(text.as_str()).map_err(HydraError::InvalidMessage)?;
                    return Ok(Some(message));
                }
                Some(Ok(Message::Ping(_))) => {
                    // Tungstenite queues the pong; flush it before waiting for more input.
                    self.socket
                        .flush()
                        .await
                        .map_err(|err| HydraError::Websocket(err.to_string()))?;
                }
                Some(Ok(Message::Pong(_))) => {}
                Some(Ok(Message::Close(_))) => {
                    // Send the queued close acknowledgement before returning to the caller.
                    self.socket
                        .flush()
                        .await
                        .map_err(|err| HydraError::Websocket(err.to_string()))?;
                    return Ok(None);
                }
                Some(Ok(Message::Binary(_))) => {
                    return Err(HydraError::UnsupportedMessage("binary"));
                }
                Some(Ok(Message::Frame(_))) => {
                    return Err(HydraError::UnsupportedMessage("raw frame"));
                }
                Some(Err(err)) => return Err(HydraError::Websocket(err.to_string())),
                None => return Ok(None),
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn accepts_http_url() {
        let config = HydraConfig {
            node_url: "http://localhost:4001".to_owned(),
        };

        assert!(HydraClient::new(config).is_ok());
    }

    #[test]
    fn rejects_invalid_url() {
        let config = HydraConfig {
            node_url: "not a url".to_owned(),
        };

        let result = HydraClient::new(config);

        assert!(matches!(result, Err(HydraError::InvalidUrl(_))));
    }

    #[test]
    fn rejects_invalid_shceme() {
        let ftp_schema = "ftp";
        let ftp_url = ftp_schema.to_owned() + "://localhost:4001";
        let config = HydraConfig {
            node_url: ftp_url.to_owned(),
        };

        let result = HydraClient::new(config);

        assert!(
            matches!(result, Err(HydraError::UnsupportedScheme(schema)) if schema == ftp_schema)
        );
    }

    #[test]
    fn parses_greetings_message() {
        let json = r#"{
           "tag": "Greetings",
           "headStatus": "Open",
           "hydraHeadId": "794b024923644b0d4585e37faff69db2aa1ca13a3eb2e97ce5693121",
           "hydraNodeVersion": "2.5.0",
           "currentSlot": 130002889
       }"#;

        let message: ServerMessage = serde_json::from_str(json).expect("Greeting should decode");

        let ServerMessage::Greetings {
            head_status,
            hydra_head_id,
            hydra_node_version,
        } = message;

        assert_eq!(head_status, HeadStatus::Open);
        assert_eq!(
            hydra_head_id.as_deref(),
            Some("794b024923644b0d4585e37faff69db2aa1ca13a3eb2e97ce5693121")
        );
        assert_eq!(hydra_node_version, "2.5.0");
    }

    #[test]
    fn parses_greetings_message_without_head_id() {
        let json = r#"{
            "tag": "Greetings",
            "headStatus": "Idle",
            "hydraHeadId": null,
            "hydraNodeVersion": "2.5.0"
        }"#;

        let message: ServerMessage = serde_json::from_str(json).expect("Greeting should decode");

        let ServerMessage::Greetings {
            head_status,
            hydra_head_id,
            hydra_node_version: _,
        } = message;

        assert_eq!(head_status, HeadStatus::Idle);
        assert_eq!(hydra_head_id, None);
    }

    #[test]
    fn parses_fanning_out_status() {
        let status: HeadStatus =
            serde_json::from_str(r#""FanningOut""#).expect("Status should decode");

        assert_eq!(status, HeadStatus::FanningOut);
    }
}
