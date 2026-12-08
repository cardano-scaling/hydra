use futures_util::{SinkExt, StreamExt};
use hydra_adapter::{
    HeadInfo, HeadStatus, HydraClient, HydraConfig, HydraConnection, HydraError, ServerMessage,
};
use std::time::Duration;
use tokio::net::{TcpListener, TcpStream};
use tokio::time::timeout;
use tokio_tungstenite::{WebSocketStream, accept_async, tungstenite::Message};

const GREETING: &str = r#"{
    "tag": "Greetings",
    "headStatus": "Idle",
    "hydraHeadId": null,
    "hydraNodeVersion": "2.5.0"
}"#;

async fn connection_pair() -> (HydraConnection, WebSocketStream<TcpStream>) {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let address = listener.local_addr().unwrap();
    let client = HydraClient::new(HydraConfig {
        node_url: format!("http://{address}"),
    })
    .unwrap();

    timeout(Duration::from_secs(5), async {
        let (connection, socket) = tokio::join!(client.connect(), async {
            let (tcp, _) = listener.accept().await.unwrap();
            accept_async(tcp).await.unwrap()
        });
        (connection.unwrap(), socket)
    })
    .await
    .expect("Local handshake timed out")
}

async fn next(connection: &mut HydraConnection) -> Result<Option<ServerMessage>, HydraError> {
    timeout(Duration::from_secs(5), connection.next_message())
        .await
        .expect("Local read timed out")
}

#[tokio::test]
async fn answers_ping_and_skips_control_messages_before_greeting() {
    let (mut connection, mut server) = connection_pair().await;
    let (message, ()) = timeout(Duration::from_secs(5), async {
        tokio::join!(next(&mut connection), async {
            server.send(Message::Pong(vec![9].into())).await.unwrap();
            server
                .send(Message::Ping(vec![1, 2, 3].into()))
                .await
                .unwrap();
            assert_eq!(
                server.next().await.unwrap().unwrap(),
                Message::Pong(vec![1, 2, 3].into())
            );
            server.send(Message::Text(GREETING.into())).await.unwrap();
        })
    })
    .await
    .expect("Ping/greeting exchange timed out");

    assert!(matches!(
        message,
        Ok(Some(ServerMessage::Greetings {
            head_status: HeadStatus::Idle,
            hydra_head_id: None,
            ..
        }))
    ));
}

#[tokio::test]
async fn invalid_json_and_unsupported_tags_return_decoding_errors() {
    let (mut connection, mut server) = connection_pair().await;
    for text in ["not json", r#"{"tag":"UnknownEvent"}"#] {
        server.send(Message::Text(text.into())).await.unwrap();
        assert!(matches!(
            next(&mut connection).await,
            Err(HydraError::InvalidMessage(_))
        ));
    }
}

#[tokio::test]
async fn binary_message_is_an_error_not_end_of_stream() {
    let (mut connection, mut server) = connection_pair().await;
    server
        .send(Message::Binary(vec![1, 2, 3].into()))
        .await
        .unwrap();
    assert!(matches!(
        next(&mut connection).await,
        Err(HydraError::UnsupportedMessage("binary"))
    ));
}

#[tokio::test]
async fn close_is_acknowledged_and_returns_none() {
    let (mut connection, mut server) = connection_pair().await;
    server.send(Message::Close(None)).await.unwrap();
    assert!(next(&mut connection).await.unwrap().is_none());
    let acknowledgement = timeout(Duration::from_secs(5), server.next())
        .await
        .expect("Close acknowledgement timed out")
        .unwrap()
        .unwrap();
    assert!(matches!(acknowledgement, Message::Close(_)));
    drop(server);
    assert!(next(&mut connection).await.unwrap().is_none());
}

#[tokio::test]
async fn abrupt_disconnect_returns_transport_error() {
    let (mut connection, server) = connection_pair().await;
    drop(server);
    assert!(matches!(
        next(&mut connection).await,
        Err(HydraError::Websocket(_))
    ));
}

#[tokio::test]
async fn greeting_initializes_head_info() {
    let (mut connection, mut server) = connection_pair().await;

    assert_eq!(connection.head_info(), None);

    server.send(Message::Text(GREETING.into())).await.unwrap();

    let message = next(&mut connection).await.unwrap();
    assert!(matches!(message, Some(ServerMessage::Greetings { .. })));

    assert_eq!(
        connection.head_info(),
        Some(&HeadInfo {
            status: HeadStatus::Idle,
            id: None,
        })
    );
}
