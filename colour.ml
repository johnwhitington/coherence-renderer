(* \part{Colour Models and Representations} *)

(* \chaptertitle{Colour}{Representation of colours} *)

(* \epigraph{The price one pays for pursuing any profession or calling is an
intimate knowledge of its ugly side.}{\textit{James Baldwin, 1924--1987}} *)

(*This module defines colours (pixel values) and operations on them, taken from
\cite{porterduff,smithcomposit}. A colour is held in an OCaml integer as four
8-bit channels: alpha in bits 24..31, red in 16..23, green in 8..15 and blue in
0..7. This needs a 64-bit OCaml. Values have premultiplied alpha. *)

(* \intf Type for colours. *)
type colour = int 

(* \intf Compositing operators combine two colours to form another. *)
type compositing_operator = colour -> colour -> colour

(* \intf For debugging purposes, we create a compositing function which always
fails. The exception definition\ldots *)
exception Nocover

(* \intf \ldots and associated compositing function. *)
let nocover _ _ = raise Nocover

(* \section{Forming and converting between representations.} *)

(* Build a colour from components, each on $0..255$. *)
let colour_of_rgba r g b a =
  (a lsl 24) lor (r lsl 16) lor (g lsl 8) lor b

(* Extract components from a colour *)
let red_of_colour c = (c lsr 16) land 0xFF

let green_of_colour c = (c lsr 8) land 0xFF

let blue_of_colour c = c land 0xFF

let alpha_of_colour c = (c lsr 24) land 0xFF

let rgba_of_colour c =
  red_of_colour c, green_of_colour c, blue_of_colour c, alpha_of_colour c

(* \intf Floating point version. *)
let colour_of_rgba_float r g b a =
  assert (r >= 0. && g >= 0. && b >= 0. && a >= 0.);
  assert (r <= 1. && g <= 1. && b <= 1. && a <= 1.);
  let conv x = int_of_float (x *. 255.) in
    colour_of_rgba (conv r) (conv g) (conv b) (conv a)

(* \intf The same for when we have a tuple (it is important to minimise tuple
creations and destructions in code calling these routines, since they form the
core of the compositing code). *)
let colour_of_rgba_tuple (r, g, b, a) = colour_of_rgba r g b a

(* \intf Make a colour up from a single channel value. *)
let colour_of_channel a = colour_of_rgba a a a a

(* \intf The clear colour. (Here we see an attendant advantage of premultiplied
alpha: there is only one value for clear. *)
let clear = colour_of_rgba 0 0 0 0

(* \intf Remove all but one colour channel from a colour, retaining the alpha. *)
let red_channel c =
  colour_of_rgba (red_of_colour c) 0 0 (alpha_of_colour c)

let green_channel c =
  colour_of_rgba 0 (green_of_colour c) 0 (alpha_of_colour c)

let blue_channel c =
  colour_of_rgba 0 0 (blue_of_colour c) (alpha_of_colour c)

(* \intf Average r, g, b and replace them with that coverage.  Alpha unaltered.
*)
let monochrome c =
  let r, g, b, a = rgba_of_colour c in
    let av = (r + g + b) / 3 in
      colour_of_rgba av av av a

(* \section{Compositing functions} *)

(* Divide a number between 0 and 65534 inclusive by 255. \SPEED{Is this
actually faster than a divide instruction when compiled with caml in native
code?} *)
let div255 i = (i + (i lsr 8) + 1) lsr 8

(* \intf Porter/Duff dissolve operator. Dissolve [col] by [delta]. We use a
label for the delta to make calls easier to read. *)
let dissolve col ~delta =
  assert (delta >=0 && delta <= 255);
  if delta = 0 then clear
  else if delta = 255 then col else
    let delta = if delta > 255 || delta < 0 then 255 else delta in
      let r = red_of_colour col
      and g = green_of_colour col
      and b = blue_of_colour col
      and a = alpha_of_colour col in
        let r' = div255 (r * delta)
        and g' = div255 (g * delta)
        and b' = div255 (b * delta)
        and a' = div255 (a * delta) in
            colour_of_rgba r' g' b' a'

(* The following implementation of the Porter/Duff `over' operator is courtesy
of Alvy Ray Smith at Microsoft. *)

(* Linear interpolation from [p] to [q] by [a]. All on $0..255$. *)
let prelerp p q a =
  p + q - let t = a * p + 128 in ((t lsr 8) + t) lsr 8
  
(* \intf The compositing function itself. *)
let over a b =
  let aa = alpha_of_colour a in
    if aa = 0 then b else if aa = 255 then a else
    let ra = red_of_colour a
    and ga = green_of_colour a
    and ba = blue_of_colour a in
      let ab = alpha_of_colour b
      and rb = red_of_colour b
      and gb = green_of_colour b
      and bb = blue_of_colour b in
        let r' = prelerp rb ra aa
        and g' = prelerp gb ga aa
        and b' = prelerp bb ba aa
        and a' = prelerp ab aa aa in
          colour_of_rgba r' g' b' a'

(* \intf Over for just the alpha channel --- used, for instance, in stamping
brushstrokes. *)
let alpha_over a b =
  let aa = alpha_of_colour a in
    if aa = 0 then b else if aa = 255 then a else
      let ab = alpha_of_colour b in
        colour_of_rgba 0 0 0 (prelerp ab aa aa)

(* \intf Porter/Duff `plus` operator. *)
let pd_plus a b =
  let ar = red_of_colour a
  and ag = green_of_colour a
  and ab = blue_of_colour a
  and aa = alpha_of_colour a
  and br = red_of_colour b
  and bg = green_of_colour b
  and bb = blue_of_colour b
  and ba = alpha_of_colour b in
    assert (ar + br <= 255);
    assert (ag + bg <= 255);
    assert (ab + bb <= 255);
    assert (aa + ba <= 255);
    colour_of_rgba (ar + br) (ag + bg) (ab + bb) (aa + ba)

(* \intf Dissolve between [a] and [b] by [alpha] *)
let dissolve_between ~a b ~alpha =
  assert (alpha >= 0 && alpha <= 255);
  if alpha = 0 then b
  else if alpha = 255 then a else
    let a' = dissolve a ~delta:alpha
    and b' = dissolve b ~delta:(255 - alpha) in
      pd_plus a' b'

(* \intf Predicate to determine if a colour is opaque *)
let opaque col =
  alpha_of_colour col = 255

let transparent col =
  alpha_of_colour col = 0

(* Multiplication. If [a, b] on 0\ldots 255, returns [a] multiplied by
[b] considered to be on 0\ldots 1. *)
let int_mult a b =
  if b = 255 then a else
    let t = a * b in
      ((t lsl 8) + t) lsr 16

(* \intf Unpremultiply a colour, returning the components. *)
let unpremul_rgb c =
  let r, g, b, a = rgba_of_colour c in
    if a = 0 then 0, 0, 0 else
    if a = 255 then r, g, b else
      let r = (r * 255) / a
      and g = (g * 255) / a
      and b = (b * 255) / a in
        r, g, b

let unpremul_components c =
  let r, g, b, a = rgba_of_colour c in
    if a = 0 then 0, 0, 0, 0 else
    if a = 255 then r, g, b, 255 else
      let r = (r * 255) / a
      and g = (g * 255) / a
      and b = (b * 255) / a in
        r, g, b, a

(* \intf Premultiply a colour held in unpremultiplied form. *)
let premul r g b a =
  int_mult r a, int_mult g a, int_mult b a, a

(* \section{Standard colours} *)

(* Make an opaque colour. *)
let mkcol r g b =
  colour_of_rgba_tuple (premul r g b 255)

let white = mkcol 255 255 255

(* These all appear in the interface. *)
let aliceblue = mkcol 240 248 255
let antiquewhite = mkcol 250 235 215 
let aqua = mkcol 0 255 255 
let aquamarine = mkcol 127 255 212 
let azure = mkcol 240 255 255 
let beige = mkcol 245 245 220 
let bisque = mkcol 255 228 196 
let black = mkcol 0 0 0 
let blanchedalmond = mkcol 255 235 205 
let blue = mkcol 0 0 255 
let blueviolet = mkcol 138 43 226 
let brown = mkcol 165 42 42 
let burlywood = mkcol 222 184 135 
let cadetblue = mkcol 95 158 160 
let chartreuse = mkcol 127 255 0 
let chocolate = mkcol 210 105 30 
let coral = mkcol 255 127 80 
let cornflowerblue = mkcol 100 149 237 
let cornsilk = mkcol 255 248 220 
let crimson = mkcol 220 20 60 
let cyan = mkcol 0 255 255 
let darkblue = mkcol 0 0 139 
let darkcyan = mkcol 0 139 139 
let darkgoldenrod = mkcol 184 134 11 
let darkgray = mkcol 169 169 169 
let darkgreen = mkcol 0 100 0 
let darkgrey = mkcol 169 169 169 
let darkkhaki = mkcol 189 183 107 
let darkmagenta = mkcol 139 0 139 
let darkolivegreen = mkcol 85 107 47 
let darkorange = mkcol 255 140 0 
let darkorchid = mkcol 153 50 204 
let darkred = mkcol 139 0 0 
let darksalmon = mkcol 233 150 122 
let darkseagreen = mkcol 143 188 143 
let darkslateblue = mkcol 72 61 139 
let darkslategray = mkcol 47 79 79 
let darkslategrey = mkcol 47 79 79 
let darkturquoise = mkcol 0 206 209 
let darkviolet = mkcol 148 0 211 
let deeppink = mkcol 255 20 147 
let deepskyblue = mkcol 0 191 255 
let dimgray = mkcol 105 105 105 
let dimgrey = mkcol 105 105 105 
let dodgerblue = mkcol 30 144 255 
let firebrick = mkcol 178 34 34 
let floralwhite = mkcol 255 250 240 
let forestgreen = mkcol 34 139 34 
let fuchsia = mkcol 255 0 255 
let gainsboro = mkcol 220 220 220 
let ghostwhite = mkcol 248 248 255 
let gold = mkcol 255 215 0 
let goldenrod = mkcol 218 165 32 
let gray = mkcol 128 128 128 
let grey = mkcol 128 128 128 
let green = mkcol 0 128 0 
let greenyellow = mkcol 173 255 47 
let honeydew = mkcol 240 255 240 
let hotpink = mkcol 255 105 180 
let indianred = mkcol 205 92 92 
let indigo = mkcol 75 0 130 
let ivory = mkcol 255 255 240 
let khaki = mkcol 240 230 140 
let lavender = mkcol 230 230 250 
let lavenderblush = mkcol 255 240 245 
let lawngreen = mkcol 124 252 0 
let lemonchiffon = mkcol 255 250 205 
let lightblue = mkcol 173 216 230 
let lightcoral = mkcol 240 128 128 
let lightcyan = mkcol 224 255 255 
let lightgoldenrodyellow = mkcol 250 250 210 
let lightgray = mkcol 211 211 211 
let lightgreen = mkcol 144 238 144 
let lightgrey = mkcol 211 211 211 
let lightpink = mkcol 255 182 193 
let lightsalmon = mkcol 255 160 122 
let lightseagreen = mkcol 32 178 170 
let lightskyblue = mkcol 135 206 250 
let lightslategray = mkcol 119 136 153 
let lightslategrey = mkcol 119 136 153 
let lightsteelblue = mkcol 176 196 222 
let lightyellow = mkcol 255 255 224 
let lime = mkcol 0 255 0 
let limegreen = mkcol 50 205 50 
let linen = mkcol 250 240 230 
let magenta = mkcol 255 0 255 
let maroon = mkcol 128 0 0 
let mediumaquamarine = mkcol 102 205 170 
let mediumblue = mkcol 0 0 205 
let mediumorchid = mkcol 186 85 211 
let mediumpurple = mkcol 147 112 219 
let mediumseagreen = mkcol 60 179 113 
let mediumslateblue = mkcol 123 104 238 
let mediumspringgreen = mkcol 0 250 154 
let mediumturquoise = mkcol 72 209 204 
let mediumvioletred = mkcol 199 21 133 
let midnightblue = mkcol 25 25 112 
let mintcream = mkcol 245 255 250 
let mistyrose = mkcol 255 228 225 
let moccasin = mkcol 255 228 181 
let navajowhite = mkcol 255 222 173 
let navy = mkcol 0 0 128 
let oldlace = mkcol 253 245 230 
let olive = mkcol 128 128 0 
let olivedrab = mkcol 107 142 35 
let orange = mkcol 255 165 0 
let orangered = mkcol 255 69 0 
let orchid = mkcol 218 112 214 
let palegoldenrod = mkcol 238 232 170 
let palegreen = mkcol 152 251 152 
let paleturquoise = mkcol 175 238 238 
let palevioletred = mkcol 219 112 147 
let papayawhip = mkcol 255 239 213 
let peachpuff = mkcol 255 218 185 
let peru = mkcol 205 133 63 
let pink = mkcol 255 192 203 
let plum = mkcol 221 160 221 
let powderblue = mkcol 176 224 230 
let purple = mkcol 128 0 128 
let red = mkcol 255 0 0 
let rosybrown = mkcol 188 143 143 
let royalblue = mkcol 65 105 225 
let saddlebrown = mkcol 139 69 19 
let salmon = mkcol 250 128 114 
let sandybrown = mkcol 244 164 96 
let seagreen = mkcol 46 139 87 
let seashell = mkcol 255 245 238 
let sienna = mkcol 160 82 45 
let silver = mkcol 192 192 192 
let skyblue = mkcol 135 206 235 
let slateblue = mkcol 106 90 205 
let slategray = mkcol 112 128 144 
let slategrey = mkcol 112 128 144 
let snow = mkcol 255 250 250 
let springgreen = mkcol 0 255 127 
let steelblue = mkcol 70 130 180 
let tan = mkcol 210 180 140 
let teal = mkcol 0 128 128 
let thistle = mkcol 216 191 216 
let tomato = mkcol 255 99 71 
let turquoise = mkcol 64 224 208 
let violet = mkcol 238 130 238 
let wheat = mkcol 245 222 179 
let whitesmoke = mkcol 245 245 245 
let yellow = mkcol 255 255 0 
let yellowgreen = mkcol 154 205 50

