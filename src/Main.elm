module Main exposing (main)

import App
import Browser
import View


main : Program () App.Model App.Msg
main =
    Browser.element
        { init = App.init
        , update = App.update
        , view = View.view
        , subscriptions = App.subscriptions
        }
