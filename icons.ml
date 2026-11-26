(* \chaptertitle{Icons}{Toolbar icons} *)
open Pdfutil
open Render

(* Icons are 32x32 window units, so rendered at 32 times the display scale. *)
let icon_size () = Wxgui.px 32

(* Create a view from just a scene. *)
let view_from_scene scene =
  {scene = scene;
   pages = [];
   window = Wxgui.nullwindow;
   background = [primobj Colour.clear (Rectangle (1., 1., float (icon_size ()), float (icon_size ())))];
   selections = (Size, ([], []));
   master_update = Sprite.box 1 1 (icon_size ()) (icon_size ());
   rubberband = None;
   tool = Wxgui.Select}

(* Fit a scene to the icon size. *)
let fit_icon_scene scene =
  let scaled =
    map
      (transform_renderobject (Pdftransform.Scale ((0., 0.), Wxgui.pxf 0.1, Wxgui.pxf ~-.0.1)))
      scene
  in
    map (position_anchor Centre (Wxgui.pxf 16., Wxgui.pxf 16.)) scaled

(* Render an icon, given a scene. *)
let render_icon scene =
  let n = icon_size () in
  let rendered = render_frame (Id.new_ids ()) (view_from_scene scene) (Sprite.box 1 1 n n) in
    Sprite.flatten_sprite 0 rendered Colour.white

