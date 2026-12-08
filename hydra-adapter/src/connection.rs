use crate::{HeadInfo, HydraError, HydraSocket, ServerMessage};
use futures_util::{SinkExt, StreamExt};
use tokio_tungstenite::tungstenite::Message;

pub struct HydraConnection {
    socket: HydraSocket,
    head_info: Option<HeadInfo>,
}

impl HydraConnection {
    pub(crate) fn new(socket: HydraSocket) -> Self {
        Self {
            socket,
            head_info: None,
        }
    }

    /// Read the next supported Hydra message, or None when the connection closes.
    /// Callers can wrap this operation in a timeout appropriate to their workflow.
    pub async fn next_message(&mut self) -> Result<Option<ServerMessage>, HydraError> {
        loop {
            match self.socket.next().await {
                Some(Ok(Message::Text(text))) => {
                    let message =
                        serde_json::from_str(text.as_str()).map_err(HydraError::InvalidMessage)?;
                    match &message {
                        ServerMessage::Greetings {
                            head_status,
                            hydra_head_id,
                            ..
                        } => {
                            self.head_info = Some(HeadInfo {
                                status: *head_status,
                                id: *hydra_head_id,
                            })
                        }
                    }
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

    pub fn head_info(&self) -> Option<&HeadInfo> {
        self.head_info.as_ref()
    }
}
