module Timed exposing (Timed)

import Time


type alias Timed a =
    { a | at : Time.Posix }



-- at : Timed a -> Time.Posix
-- at (Timed a) =
--        a.at
