module Hydra.Painter where

import Hydra.Cardano.Api hiding (getVerificationKey)
import Hydra.Prelude

import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import Control.Exception (IOException)
import Data.Aeson qualified as Aeson
import Data.Secret (Secret, mkSecret, withSecret)
import Data.Text (unpack)
import Hydra.API.ClientInput (ClientInput (NewTx))
import Hydra.Chain.Direct.State ()
import Hydra.Ledger.Cardano.Builder qualified as Builder
import Hydra.Network (Host (..))
import Hydra.Node.Util (readFileTextEnvelopeThrow)
import Hydra.Tx.Crypto (getVerificationKey)
import Network.HTTP.Conduit (parseUrlThrow)
import Network.HTTP.Simple (getResponseBody, httpJSON)
import Network.WebSockets (Connection, runClient, sendTextData)
import Network.WebSockets.Connection (receive)

data Pixel = Pixel
  { x, y, red, green, blue :: Word8
  }

paintPixel :: NetworkId -> FilePath -> Host -> Connection -> Pixel -> IO ()
paintPixel networkId signingKeyPath host cnx pixel = do
  sk <- mkSecret <$> readFileTextEnvelopeThrow signingKeyPath
  let myAddress = mkVkAddress networkId $ getVerificationKey sk
  flushQueue
  mHeadUTxO <- requestHeadUTxO host
  case mHeadUTxO of
    Just utxo ->
      case UTxO.find (\TxOut{txOutAddress} -> txOutAddress == myAddress) utxo of
        Nothing -> fail $ "No UTxO owned by " <> show myAddress
        Just (txIn, txOut) ->
          case mkPaintTx (txIn, txOut) sk pixel of
            Right tx -> sendTextData cnx $ Aeson.encode $ NewTx tx
            Left err -> fail $ "Failed to build pixel transaction " <> show err
    Nothing -> fail "Head UTxO is empty"
 where
  flushQueue =
    raceLabelled_ ("thread-delay", threadDelay 0.25) ("flush-queue", void (receive cnx) >> flushQueue)

requestHeadUTxO :: Host -> IO (Maybe UTxO)
requestHeadUTxO host = do
  resp <-
    parseUrlThrow ("GET " <> unpack (hydraNodeBaseUrl host) <> "/snapshot/utxo")
      >>= httpJSON
  pure $ getResponseBody resp
 where
  hydraNodeBaseUrl Host{hostname, port} = hostname <> show port

-- | Same as 'withClient' except we don't retry if connection fails.
withClientNoRetry :: Host -> (Connection -> IO ()) -> IO ()
withClientNoRetry Host{hostname, port} action =
  runClient (toString hostname) (fromIntegral port) "/?history=yes" action
    `catch` \(e :: IOException) -> print e >> threadDelay 1

withClient :: Host -> (Connection -> IO ()) -> IO ()
withClient Host{hostname, port} action =
  retry
 where
  retry = do
    putTextLn $ "Connecting to Hydra API on " <> hostname <> ":" <> show port <> ".."
    runClient (toString hostname) (fromIntegral port) "/?history=yes" action
      `catch` \(e :: IOException) -> print e >> threadDelay 1 >> retry

-- | Create a zero-fee, payment cardano transaction with pixel metadata, which
-- just re-spends the given UTxO.
mkPaintTx ::
  -- | UTxO to spend
  (TxIn, TxOut CtxUTxO) ->
  -- | Signing key which owns the UTxO.
  Secret (SigningKey PaymentKey) ->
  Pixel ->
  Either Builder.TransactionConstructionError Tx
mkPaintTx (txin, txOut) sk Pixel{x, y, red, green, blue} = do
  tx <- Builder.makeTransaction [fromCtxUTxOTxOut txOut] bodyContent
  pure $ withSecret sk $ \rawSk -> signShelleyTransaction (getTxBody tx) [WitnessPaymentKey rawSk]
 where
  bodyContent =
    Exp.defaultTxBodyContent
      & Builder.addKeyInputs [txin]
      & Exp.setTxFee 0
      & Exp.setTxMetadata (TxMetadata $ fromList [(14, listOfInts)])

  listOfInts = TxMetaList $ TxMetaNumber . fromIntegral <$> [x, y, red, green, blue]
