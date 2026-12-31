module Script.Hello where

import Prelude
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = log "hello from script"
