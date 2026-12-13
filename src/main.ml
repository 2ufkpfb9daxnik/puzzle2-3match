let window_width = 680
let window_height = 640
let title = "puzzle2-3match"
let fps = 60

(* utf8のコードポイントを作る *)
let utf8_codepoints str =
  let len = String.length str in
  let rec loop i acc =
    if i >= len then List.rev acc 
    else
      let dec = String.get_utf_8_uchar str i in
      let u = Uchar.to_int (Uchar.utf_decode_uchar dec) in
      let step = Uchar.utf_decode_length dec in
      loop ( i + step ) ( u :: acc )
  in
  loop 0 []

type color =
  | Red
  | Blue
  | Green
  | Yellow
  | Purple

type shape =
  | Circle
  | Square
  | Triangle
  | Star
  | Cross

type piece = {
  color : color;
  shape : shape;
}

let all_colors = [ Red ; Blue ; Green ; Yellow ; Purple ]
let all_shapes = [ Circle ; Square ; Triangle ; Star ; Cross ]

let color_to_raylib = function
  | Red ->    Raylib.Color.red
  | Blue ->   Raylib.Color.blue
  | Green ->  Raylib.Color.green
  | Yellow -> Raylib.Color.yellow
  | Purple -> Raylib.Color.purple
  
let shape_to_symbol = function
  | Circle ->   "●"
  | Square ->   "■"
  | Triangle -> "▲"
  | Star ->     "★"
  | Cross ->    "✚"


(* ランダムに駒を生成する *)
let random_piece () = 
  let c = List.nth all_colors (Random.int (List.length all_colors)) in
  let s = List.nth all_shapes (Random.int (List.length all_shapes)) in
  { color = c ; shape = s }

(* 駒を描画する *)
let draw_piece font cx cy font_size p =
  let symbol = shape_to_symbol p.shape in
  let col = color_to_raylib p.color in
  let text_size = Raylib.measure_text_ex font symbol font_size 0.0 in
  let x = cx -. (Raylib.Vector2.x text_size *. 0.5) in
  let y = cy -. (Raylib.Vector2.y text_size *. 0.5) in
  Raylib.draw_text_ex font symbol (Raylib.Vector2.create x y) font_size 0.0 col 

let grid_size = 7
let cell_size = 80.0

(* 盤面の左上の座標を返す*)
let board_offset () =
  let board_px = float_of_int grid_size *. cell_size in
  (((float_of_int window_width) -. board_px) *. 0.5, ((float_of_int window_width) -. board_px) *. 0.5)

(* ピクセル座標をマスの座標へ変換する*)
let screen_to_cell mx my =
  let offset_x, offset_y = board_offset () in
  let fx = float_of_int mx -. offset_x in
  let fy = float_of_int my -. offset_y in
  if fx < 0.0 || fy < 0.0 then None
  else
    let col = int_of_float (fx /. cell_size) in
    let row = int_of_float (fy /. cell_size) in
    if row < grid_size && col < grid_size 
      then Some (row, col) 
      else None

(* 隣接しているか判定する *)
let is_adjacent (r1, c1) (r2, c2) =
  abs (r1 - r2) + abs (c1 - c2) = 1

(* 駒を入れ替える *)
let swap_cells board (r1, c1) (r2, c2) =
  let temp = board.(r1).(c1) in
  board.(r1).(c1) <- board.(r2).(c2);
  board.(r2).(c2) <- temp

(* マッチ判定・消去 *)
let collect_line_matches board proj coords =
  let flush run acc = 
    if List.length 3 <= run 
      then run @ acc 
      else acc 
  in
  

(* 盤面データを作成する *)
let create_board () =
  Array.init grid_size (fun _ ->
    Array.init grid_size (fun _ -> Some (random_piece ())))

(* 盤面を描画する *)
let draw_board font board selected =
  let offset_x, offset_y = board_offset () in
  for row = 0 to grid_size - 1 do
    for col = 0 to grid_size - 1 do
      let x = offset_x +. (float_of_int col *. cell_size) in
      let y = offset_y +. (float_of_int row *. cell_size) in
      Raylib.draw_rectangle_lines
        (int_of_float x)
        (int_of_float y)
        (int_of_float cell_size)
        (int_of_float cell_size)
        Raylib.Color.lightgray;
      begin match board.(row).(col) with
      | Some p ->
          draw_piece font (x +. (cell_size *. 0.5)) (y +. (cell_size *. 0.5)) 48.0 p
      | None -> () end;
      if selected = Some (row, col) then
        for d = 0 to 2 do
          Raylib.draw_rectangle_lines
            (int_of_float x + d)
            (int_of_float y + d)
            (int_of_float cell_size - (d * 2))
            (int_of_float cell_size - (d * 2))
            Raylib.Color.red
        done
    done
  done


let () =
  Raylib.init_window window_height window_width title;
  Raylib.set_target_fps fps;

  Random.self_init ();
  
  let sample_text = "★●■▲✚" in
  let codepoints = Raylib.CArray.of_list Ctypes.int (utf8_codepoints sample_text) in
  let font = Raylib.load_font_ex "NotoSansJP-Black.ttf" 48 (Some codepoints) in

  let board = create_board () in
  let selected = ref None in

  while not (Raylib.window_should_close ()) do
    if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left then begin
      let clicked = screen_to_cell (Raylib.get_mouse_x ()) (Raylib.get_mouse_y ()) in
      match (!selected, clicked) with
      | _, None ->
          selected := None
      | None, Some pos ->
          selected := Some pos
      | Some prev, Some curr when prev = curr ->
          selected := None
      | Some prev, Some curr when is_adjacent prev curr ->
          swap_cells board prev curr;
          selected := None
      | Some _, Some curr ->
          selected := Some curr end;

    Raylib.begin_drawing ();    

    Raylib.clear_background Raylib.Color.raywhite;
    draw_board font board !selected;

    Raylib.end_drawing ()
  done;

  Raylib.unload_font font;


  Raylib.close_window ()
