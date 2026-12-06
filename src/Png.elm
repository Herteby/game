module Png exposing (lookupTable, rgb)

{-| Minimal PNG encoders, much faster than Image.toPngUrl for our small images:
they write fewer bytes per pixel and let us pick a cheaper compression.
-}

import Base64
import Bitwise
import Bytes exposing (Bytes, Endianness(..))
import Bytes.Encode as E exposing (Encoder)
import Flate


{-| A lookup table for Playground.tilemap: each value (0-255) ends up in the alpha
channel of an otherwise black pixel. Rows go top to bottom.
-}
lookupTable : List (List Int) -> String
lookupTable rows =
    encode
        4
        (List.map (List.map (\a -> E.unsignedInt16 BE a)) rows)
        rows


{-| An opaque image from 0xRRGGBBAA pixels (alpha is ignored). Rows go top to bottom.
-}
rgb : List (List Int) -> String
rgb rows =
    encode
        2
        (List.map
            (List.map
                (\px ->
                    E.sequence
                        [ E.unsignedInt16 BE (Bitwise.shiftRightZfBy 16 px)
                        , E.unsignedInt8 (Bitwise.and 0xFF (Bitwise.shiftRightZfBy 8 px))
                        ]
                )
            )
            rows
        )
        rows


encode : Int -> List (List Encoder) -> List (List Int) -> String
encode colorType encodedRows rows =
    let
        width =
            rows |> List.head |> Maybe.map List.length |> Maybe.withDefault 0

        height =
            List.length rows

        -- every scanline starts with filter type 0 (none)
        raw =
            encodedRows
                |> List.map (\row -> E.sequence (E.unsignedInt8 0 :: row))
                |> E.sequence
                |> E.encode

        compressed =
            -- static huffman with a small window: ~4x faster than elm-image's default
            -- settings, and the output is about as small for these images
            Flate.deflateZlibWithOptions (Flate.Static (Flate.WithWindowSize 256)) raw

        ihdr =
            E.sequence
                [ E.unsignedInt32 BE width
                , E.unsignedInt32 BE height
                , E.unsignedInt8 8
                , E.unsignedInt8 colorType
                , E.unsignedInt8 0
                , E.unsignedInt8 0
                , E.unsignedInt8 0
                ]
                |> E.encode
    in
    E.sequence
        [ E.sequence (List.map E.unsignedInt8 [ 137, 80, 78, 71, 13, 10, 26, 10 ])
        , chunk 0x49484452 ihdr
        , chunk 0x49444154 compressed
        , chunk 0x49454E44 (E.encode (E.sequence []))
        ]
        |> E.encode
        |> Base64.fromBytes
        |> Maybe.withDefault ""
        |> (++) "data:image/png;base64,"


chunk : Int -> Bytes -> Encoder
chunk kind data =
    let
        kindAndData =
            E.encode (E.sequence [ E.unsignedInt32 BE kind, E.bytes data ])
    in
    E.sequence
        [ E.unsignedInt32 BE (Bytes.width data)
        , E.bytes kindAndData
        , E.unsignedInt32 BE (Flate.crc32 kindAndData)
        ]
