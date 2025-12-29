open Notty

let rows = 25 (* height *)
let cols = 30 (* width *)

let tl = "┌"
let tr = "┐"

let bl = "└"
let br = "┘"
let h  = "─"
let v  = "│"

let repeat c n = String.concat "" (List.init n (fun _ -> c))

let top = tl ^ repeat h cols ^ tr

let sides_f = v ^ String.make cols '.' ^ v

let bottom = bl ^ repeat h cols ^ br

let sides = 
  List.init rows (fun _ -> I.string A.empty sides_f) 
  |> List.fold_left (fun acc row -> I.(acc <-> row)) 
  (I.string A.empty sides_f)

let draw_board = 
  let open I in
  I.string A.empty top
  <-> sides
  <-> I.string A.empty bottom

let center term board = 
  let term_w, term_h = Notty_unix.Term.size term in
  let img_w = I.width board in
  let img_h = I.height board in 
  let pad_x = max 0 ((term_w - img_w) / 2) in
  let pad_y = max 0 ((term_h - img_h) / 2) in 
  I.pad ~l:pad_x ~r:pad_x ~t:pad_y ~b:pad_y board


(* tetrominos *)

type cell = int * int
type tetromino = 
  {
    blocks : cell list;
    color : Notty.A.t
  }

type piece_t =
  {
    shape : tetromino;
    x : int; 
    y : int;
  }

let t_tetro =
  {
    blocks = [ (1, 0); (0, 1); (1, 1); (2, 1);];
    color = Notty.A.(fg magenta)
  }

let l_tetro =
  {
    blocks = [ (0, 0); (0, 1); (1, 1); (2, 1); ];
    color = Notty.A.(fg red)
  }

let current_piece = 
  {
    shape = t_tetro;
    x = 4; 
    y = 0;
  }

let cell_w = 2
let cell_h = 1

let draw_tetro (t : piece_t) =
  let draw_shape color = I.string color "██" in

  let put_at x y img = I.pad ~l:(x * cell_w) ~t:(y * cell_h) img in

  t.shape.blocks |> List.map (fun (bx, by) -> draw_shape t.shape.color |>
  put_at (t.x + bx) (t.y + by)) |>
  List.fold_left (fun acc img -> I.(acc </> img)) I.empty

let fall tetro = 
  {tetro with y = tetro.y + 1}

let inside_board x y =
  x >= 0 && x < cols && y >= 0 && y < rows

let piece_fits p =
List.for_all
  (fun (bx, by) ->
    let x = p.x + bx in
    let y = p.y + by in
    inside_board x y)
  p.shape.blocks


let try_fall p =
let next = { p with y = p.y + 1 } in
if piece_fits next then
  Some next
else
  None

let rotate_block (px, py) (bx, by) =
(px - (by - py), py + (bx - px))


let rotate_tetro (t : tetromino) =
  let pivot = (1, 1) in
  {
    t with
    blocks = List.map (rotate_block pivot) t.blocks
  }
let rotate p=
  { p with shape = rotate_tetro p.shape}

let rec loop term piece =
  Notty_unix.Term.image term
  (I.(draw_tetro piece </> draw_board |> center term));
  Unix.sleepf 0.3;

  match try_fall piece with
  | Some next -> loop term next
  | None -> loop term piece

let () =
  let term = Notty_unix.Term.create ~nosig:false () in
  loop term current_piece 
  |> Notty_unix.output_image



