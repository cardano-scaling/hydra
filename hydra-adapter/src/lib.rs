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
}
