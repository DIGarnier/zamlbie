(** People as they are in the lab, but on the page. *)

type look =
  | Someone of Game.role
  | Player of Game.role
  | Nobody  (** A place that is still free. *)

open struct
  let svg look =
    let role : Game.role =
      match look with
      | Someone role | Player role -> role
      | Nobody -> Human
    in
    let pixels = Buffer.create 2048 in
    Person.iter
      role
      ~is_player:(look = Player role)
      (fun ~x ~y color ->
        let color =
          if look = Nobody
          then "#323c40"
          else Printf.sprintf "#%06x" (Color.to_bits color)
        in
        (* A bit too large, or there would be lines between them. *)
        Printf.bprintf
          pixels
          {|<path fill="%s" d="M%d %dh1.03v2.03h-1.03z"/>|}
          color
          x
          (2 * y));
    Printf.sprintf
      {|<svg viewBox="0 0 %d %d" shape-rendering="crispEdges">%s</svg>|}
      Person.width
      (2 * Person.height)
      (Buffer.contents pixels)
  ;;
end

(** In the language of the page. They are side by side, and [label] is for those who don't
    see them. *)
let row looks ~label =
  Printf.sprintf
    {|<div class="people" role="img" aria-label="%s">%s</div>|}
    label
    (String.concat "" (List.map svg looks))
;;
