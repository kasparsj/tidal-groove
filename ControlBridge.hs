module ControlBridge (openBridgeG) where

import Control.Concurrent
import Control.Exception (onException)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (catchIOError)
import Control.Monad (forever, when, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Network.Socket
import Network.Socket.ByteString (recvFrom, sendTo)
import qualified Sound.Osc as OSC
import Sound.Tidal.Context hiding (when)

-- Explicitly opened, private loopback control socket. Feedback originates
-- from the same socket, so a receiver can verify its configured source port.
-- The score owns the map, including the scheduled position on reset.
openBridgeG :: (Time -> State -> IO [Int])
            -> (Stream -> Int -> Int -> IO ())
            -> Stream -> Int -> Int -> IO (IO ())
openBridgeG feedback applyControl stream inputPort feedbackPort
  | any (\p -> p <= 0 || p > 65535) [inputPort,feedbackPort] || inputPort == feedbackPort =
      ioError (userError "Invalid Groove UDP ports")
  | otherwise = do
      sock <- socket AF_INET Datagram defaultProtocol
      bind sock (local inputPort) `onException` close sock
      receiveThread <- forkIO $ forever $ do
        (bytes,source) <- recvFrom sock 4096
        -- decodeMessage permits trailing data. Only decode the exact fixed
        -- address, typetags and two Int32 words in this controller protocol.
        when (isLocal source && BS.length bytes == 24 && header `BS.isPrefixOf` bytes) $
          case OSC.decodeMessage (BL.fromStrict bytes) of
            OSC.Message _ [OSC.Int32 index,OSC.Int32 value] ->
              applyControl stream (fromIntegral index) (fromIntegral value)
            _ -> pure ()
      publishThread <- forkIO $ forever $ do
        t <- streamGetnow stream
        vs <- readMVar (sStateMV stream)
        values <- feedback t (State (Arc t t) vs)
        let msg = OSC.Message "/groove/state" (map (OSC.Int32 . fromIntegral) values)
        catchIOError (void $ sendTo sock (BL.toStrict (OSC.encodeMessage msg)) (local feedbackPort)) $ \err -> do
          hPutStrLn stderr ("Groove feedback failed, retrying in one second: " ++ show err)
          threadDelay 900000
        threadDelay 100000
      pure (killThread receiveThread >> killThread publishThread >> close sock)
  where header = BS.take 16 $ BL.toStrict $ OSC.encodeMessage
          (OSC.Message "/groove/cc" [OSC.Int32 0,OSC.Int32 0])
        host = tupleToHostAddress (127,0,0,1)
        local p = SockAddrInet (fromIntegral p) host
        isLocal (SockAddrInet _ address) = address == host
        isLocal _ = False
