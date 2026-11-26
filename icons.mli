(** GUI Icons *)

(** Given a PDF, make it the right size for an icon. *)
val fit_icon_scene : Render.scene -> Render.scene

(** Render an icon to raw data at 32x32 window units (so 64x64 pixels on a
retina display) *)
val render_icon : Render.scene -> Canvas.canvas

