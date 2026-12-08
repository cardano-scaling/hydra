use tokio::net::TcpStream;

use serde::Deserialize;
use tokio_tungstenite::{MaybeTlsStream, WebSocketStream};

pub struct HydraConfig {
    pub node_url: String,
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

#[derive(Debug, Clone, Copy, Deserialize, PartialEq, Eq)]
pub enum HeadStatus {
    Idle,
    Open,
    Closed,
    FanoutPossible,
    FanningOut,
}

pub type HydraSocket = WebSocketStream<MaybeTlsStream<TcpStream>>;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Deserialize)]
#[serde(try_from = "String")]
pub struct HeadId([u8; 28]);

impl TryFrom<String> for HeadId {
    type Error = hex::FromHexError;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        let mut bytes = [0u8; 28];
        hex::decode_to_slice(value, &mut bytes)?;
        Ok(Self(bytes))
    }
}

#[derive(Debug, PartialEq, Eq)]
pub struct HeadInfo {
    pub status: HeadStatus,
    pub id: Option<HeadId>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TxId([u8; 32]);

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TxIn {
    pub tx_id: TxId,
    pub index: u16,
}

#[derive(Debug, Deserialize)]
#[serde(tag = "tag", rename_all_fields = "camelCase")]
pub enum ServerMessage {
    Greetings {
        head_status: HeadStatus,
        hydra_head_id: Option<HeadId>,
        hydra_node_version: String,
    },
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decodes_head_id_from_json() {
        let json = format!("\"{}\"", "ab".repeat(28));

        let id: HeadId = serde_json::from_str(&json).unwrap();

        assert_eq!(id, HeadId([0xab; 28]));
    }

    #[test]
    fn rejects_invalid_head_ids() {
        for input in [
            "ab".repeat(27), // Too short.
            "ab".repeat(29), // Too long.
            "zz".repeat(28), // Invalid hex.
        ] {
            let json = format!("\"{input}\"");

            assert!(serde_json::from_str::<HeadId>(&json).is_err());
        }
    }
}
