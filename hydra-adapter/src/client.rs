use crate::{HydraConfig, HydraConnection, HydraError};
use std::time::Duration;
use tokio::time::timeout;
use tokio_tungstenite::connect_async;
use url::Url;

pub struct HydraClient {
    config: HydraConfig,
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
            Ok(Ok((socket, _))) => Ok(HydraConnection::new(socket)),
            Ok(Err(err)) => Err(HydraError::Websocket(err.to_string())),
            Err(_) => Err(HydraError::ConnectionTimeout),
        }
    }
}
