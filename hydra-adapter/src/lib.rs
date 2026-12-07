use tokio::net::TcpStream;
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
}

pub type HydraSocket = WebSocketStream<MaybeTlsStream<TcpStream>>;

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

    pub async fn connect(&self) -> Result<HydraSocket, HydraError> {
        let mut url = Url::parse(&self.config.node_url).map_err(HydraError::InvalidUrl)?;
        let scheme = match url.scheme() {
            "http" => "ws",
            "https" => "wss",
            other => return Err(HydraError::UnsupportedScheme(other.to_owned())),
        };

        url.set_scheme(scheme)
            .map_err(|_| HydraError::UnsupportedScheme(scheme.to_owned()))?;

        match connect_async(url.as_str()).await {
            Ok((socket, _)) => Ok(socket),
            Err(err) => Err(HydraError::Websocket(err.to_string())),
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
}
