module Tool (realMain) where

import Thing (run)

realMain :: IO ()
realMain = run >> run
