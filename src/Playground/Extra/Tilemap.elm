module Playground.Extra.Tilemap exposing (animatedTilemap, tilemap)

import Math.Vector2 exposing (Vec2, vec2)
import Math.Vector4 exposing (Vec4)
import Playground.Render exposing (defaultEntitySettings)
import Playground.Shader as Shader
import WebGL exposing (Shader)
import WebGL.Shape2d exposing (Form(..), Render, Shape2d(..))
import WebGL.Texture exposing (Texture)


tilemap : Float -> Float -> String -> String -> Shape2d
tilemap =
    animatedTilemap { frames = 1, frame = 0, wave = 0 }


{-| Like `tilemap`, but the tileset holds `frames` animation frames side by side,
and `frame` picks which one to draw.

With `wave` > 0 the frame is picked per pixel instead, for wind: gusts roll across
the map diagonally, `wave` pixels per frame, every couple of pixels a little out
of step with their neighbors, and with calm stretches in between. `frame` can be
fractional then, so the gusts move smoothly. Terrain.windFrame is the same
function, for objects.
-}
animatedTilemap : { frames : Int, frame : Float, wave : Float } -> Float -> Float -> String -> String -> Shape2d
animatedTilemap { frames, frame, wave } tileW tileH tileset lut =
    Shape2d
        { x = 0
        , y = 0
        , z = 0
        , a = 0
        , sx = 1
        , sy = 1
        , o = 1
        , form =
            Textured tileset
                (\tileset_ ->
                    Shape2d
                        { x = 0
                        , y = 0
                        , z = 0
                        , a = 0
                        , sx = 1
                        , sy = 1
                        , o = 1
                        , form =
                            Textured lut
                                (\lut_ ->
                                    let
                                        ( w1, h1 ) =
                                            WebGL.Texture.size tileset_
                                                |> Tuple.mapBoth toFloat toFloat

                                        ( w2, h2 ) =
                                            WebGL.Texture.size lut_
                                                |> Tuple.mapBoth toFloat toFloat
                                    in
                                    Shape2d
                                        { x = 0
                                        , y = 0
                                        , z = 0
                                        , a = 0
                                        , sx = 1
                                        , sy = 1
                                        , o = 1
                                        , form =
                                            Form
                                                (w2 * tileW)
                                                (h2 * tileH)
                                                (\translate scaleRotateSkew z opacity ->
                                                    WebGL.entityWith
                                                        defaultEntitySettings
                                                        Shader.vertImage
                                                        fragTilemap
                                                        Shader.mesh
                                                        { uP = translate
                                                        , uT = scaleRotateSkew
                                                        , uA = opacity
                                                        , uTileSize = vec2 tileW tileH
                                                        , uAtlas = tileset_
                                                        , uAtlasSize = vec2 w1 h1
                                                        , uLut = lut_
                                                        , uLutSize = vec2 w2 h2
                                                        , uFrames = toFloat frames
                                                        , uFrame = frame
                                                        , uWave = wave
                                                        , z = z
                                                        }
                                                )
                                        }
                                )
                        }
                )
        }


fragTilemap =
    --http://media.tojicode.com/webgl-samples/tilemap.html
    [glsl|
precision mediump float;
varying vec2 uv;
uniform sampler2D uAtlas;
uniform sampler2D uLut;
uniform vec2 uAtlasSize;
uniform vec2 uLutSize;
uniform vec2 uTileSize;
uniform float uA;
uniform float uFrames;
uniform float uFrame;
uniform float uWave;

float color2float(vec4 color) {

    return
    color.a * 255.0
    + color.b * 256.0 * 255.0
    + color.g * 256.0 * 256.0 * 255.0
    + color.r * 256.0 * 256.0 * 256.0 * 255.0;
    }

// cheap hash in 0..1 that stays accurate at mediump precision
float hash(vec2 p) {
    vec3 p3 = fract(vec3(mod(p, 64.).xyx) * .1031);
    p3 += dot(p3, p3.yzx + 33.33);
    return fract((p3.x + p3.y) * p3.z);
}

/**
 * Returns accurate MOD when arguments are approximate integers.
 */
float modI(float a,float b) {
    float m=a-floor((a+0.5)/b)*b;
    return floor(m+0.5);
}

void main () {
   vec2 point = floor(uv * uLutSize);
   vec2 offset = fract(uv * uLutSize);

   //(2i + 1)/(2N) Pixel center
   vec2 coordinate = (point + 0.5) / uLutSize;
   float index = floor(color2float(texture2D(uLut, coordinate)) + 0.5);
   if (index <= 0.0) discard;
   // each animation frame is a full copy of the tileset, laid out side by side
   vec2 grid = vec2(uAtlasSize.x / uFrames, uAtlasSize.y) / uTileSize;
   // tile indexes in uAtlas starts from zero, but in lut zero is used for
   // "none" placeholder
   vec2 tile = vec2(modI((index - 1.), grid.x), int(index - 1.) / int(grid.x));
   // inverting reading botom to top
   tile.y = grid.y - tile.y - 1.;
   vec2 fragmentOffsetPx = floor(offset * uTileSize);
   float frame = mod(floor(uFrame + 0.5), uFrames);
   if (uWave > 0.) {
       // keep in sync with Terrain.windFrame
       vec2 px = point * uTileSize + fragmentOffsetPx;
       float along = px.x + px.y * 0.5;
       float jitter = hash(floor(px / 2.));
       float gust = sin(6.2831853 * (along / 512. - uFrame / 32.)) + jitter * 0.5;
       frame = gust > 0. ? mod(floor(uFrame - along / uWave + jitter * 0.75), uFrames) : 0.;
   }
   tile.x += frame * grid.x;
   //(2i + 1)/(2N) Pixel center
   vec2 pixel = (floor(tile * uTileSize + fragmentOffsetPx) + 0.5) / uAtlasSize;
   gl_FragColor = texture2D(uAtlas, pixel);
   gl_FragColor.a *= float(index != 0.);
   if(gl_FragColor.a <= 0.025) discard;
}
    |]
