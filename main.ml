let in_ch =
  if Array.length Sys.argv > 1 then open_in_bin Sys.argv.(1)
  else stdin
in

let read_byte _ = input_byte in_ch in

let print_byte b = output_byte stdout b in

let rec read_byte_unsigned _ =
  let b = read_byte() in
  if b < 0 then b + 256 else b
in

let rec shift_left x n = if n = 0 then x else shift_left (x * 2) (n - 1) in
let rec shift_right_unchecked x n = if n = 0 then x else shift_right_unchecked (x / 2) (n - 1) in

let rec imul x y =
  let rec imul_sub x y acc =
    if y = 0 then
      acc
    else if y = y / 2 * 2 then
      imul_sub (x * 2) (y / 2) acc
    else
      imul_sub (x * 2) (y / 2) (acc + x)
  in
  if y < 0 then imul_sub (-x) (-y) 0 else imul_sub x y 0
in

let rec logand x y =
  let rec and_sub x y acc reg =
    if x = 0 then acc else
    if y = 0 then acc else
    if x / 2 * 2 <> x then if y / 2 * 2 <> y then
      and_sub (x / 2) (y / 2) (acc + reg) (reg * 2)
    else
      and_sub (x / 2) (y / 2) acc (reg * 2)
    else
      and_sub (x / 2) (y / 2) acc (reg * 2)
  in
  and_sub x y 0 1
in

let rec read_bytes len =
  if len = 0 then 0 else
    let b = read_byte_unsigned() in
    let trail = read_bytes (len - 1) in
    b + trail * 256
in
    
let rec split_bits_at bits pos =
  let rest = shift_right_unchecked bits pos in
  let result = bits - shift_left rest pos in
  (result, rest)
in

let rec make_stream len = (len, 0, 0) in (* (rest stream size, rest size of bits buf, bits buf) *)

let rec expand_stream st len =
  let (stsize, bufsize, buf) = st in
  (stsize + len, bufsize, buf)
in
        
(*
input: stream, bit len
output: (result_option, result_bits, stream)
*)
let rec read_bits st len =
  let (st_size, buf_size, buf) = st in
  if buf_size = 0 then
    if st_size = 0 then
      (*これ以上streamから読めない*)
      (false, 0, st)
    else
      (*まだ読める*)
      let byte = read_byte_unsigned() in
      if len > 8 then
        let (op, bits, st) = read_bits (st_size - 1, 0, 0) (len - 8) in
        if op then (true, bits * 256 + byte, st) else (
          let (_, bs2, b2) = st in
          let st = (0, bs2 + 8, b2 * 256 + byte) in
          (false, 0, st)
        )
      else
        let (result, rest) = split_bits_at byte len in
        (true, result, (st_size - 1, 8 - len, rest))
  else
    (*前回の読み取りでbitが余った場合*)
    if len > buf_size then
      let (op, bits, st) = read_bits (st_size, 0, 0) (len - buf_size) in
      if op then (true, buf + shift_left bits buf_size, st) else (
        let (_, bs2, b2) = st in
          let st = (0, bs2 + buf_size, buf + shift_left b2 buf_size) in
          (false, 0, st)
      )
    else
      let (result, rest) = split_bits_at buf len in
      (true, result, (st_size, buf_size - len, rest))
in

let rec loop_times f n =
  let rec loop_inner i =
    if i = n then () else (f i; loop_inner (i + 1))
  in loop_inner 0
in

(*=== LZW expand ===*)

let code_size = Array.make 1 0 in
let data_top = Array.make 1 0 in
let last_code = Array.make 1 0 in
let max_table_size = 4096 in
let dummy = Array.make 1 0 in
let table = Array.make max_table_size dummy in

let rec memcpy dst dst_idx src src_idx len =
  let rec memcpy_sub idx =
    dst.(dst_idx + idx) <- src.(src_idx + idx)
  in
  loop_times memcpy_sub len
in

let rec is_full _ = if data_top.(0) = 4096 then true else false in

let rec init_table min_code_size dummy =
  let border = shift_left 1 min_code_size in

  let rec fill_idx idx =
    let data = Array.make 2 1 in
    data.(1) <- idx;
    table.(idx) <- data
  in

  let rec fill_nodata idx = table.(idx + border + 2) <- dummy in
  
  loop_times fill_idx border;
  table.(border) <- Array.make 1 (-1);     (*CLR*)
  table.(border + 1) <- Array.make 1 (-2); (*END*)
  loop_times fill_nodata (4096 - 2 - border);
  data_top.(0) <- border + 2
in

(* let rec dump_data idx data = *)
  (* print_int idx; *)
  (* print_byte 32; *)
  (* let len = data.(0) in *)
  (* let rec dump_inner i = *)
    (* print_int data.(i + 1); *)
    (* print_byte 32 *)
  (* in *)
  (* loop_times dump_inner len; *)
  (* print_byte 10 *)
(* in *)

let rec expand_loop st min_code_size idx outbuf =
  let (op, code, st) = read_bits st code_size.(0) in

  if not op then (false, idx, st) else
  let data = table.(code) in
  if data.(0) = -2 then (
    (*END*)
    (true, idx, st)
  ) else if data.(0) = -1 then (
    (*CLR*)
    init_table min_code_size dummy;
    code_size.(0) <- min_code_size + 1;
    last_code.(0) <- -1;
    expand_loop st min_code_size idx outbuf
  ) else (
    if last_code.(0) = -1 then () else (
      if is_full() then () else (
      (*add new data to table*)
        let last_data = table.(last_code.(0)) in
        let len = last_data.(0) in
        let new_data = Array.make (len + 2) (len + 1) in
        memcpy new_data 1 last_data 1 len;
        new_data.(len + 1) <- if code < data_top.(0) then
          data.(1)
        else
          last_data.(1)
        ;
        (* dump_data (data_top.(0)) new_data; *)
        table.(data_top.(0)) <- new_data;
        data_top.(0) <- data_top.(0) + 1;
        if data_top.(0) = shift_left 1 code_size.(0) then
          if code_size.(0) < 12 then
            code_size.(0) <- code_size.(0) + 1
          else ()
        else ()
      )
    );

    (*この時点でdataには実際のピクセルデータが入っているはず*)
    let data = table.(code) in
    let len = data.(0) in
    if len <= 0 then (
      (true, idx, st)
    )
    else (
      memcpy outbuf idx data 1 len;
      last_code.(0) <- code;
      expand_loop st min_code_size (idx + len) outbuf
    )
  )
in


let rec lzw_expand buf =
  let min_code_size = read_byte_unsigned() in
  code_size.(0) <- min_code_size + 1;
  last_code.(0) <- -1;
  let st = make_stream 0 in
  init_table min_code_size dummy;

  let rec loop idx st =
    let data_size = read_byte_unsigned() in
    let st = expand_stream st data_size in
    let (result, idx, st) = expand_loop st min_code_size idx buf in
    if result then
      ()
    else 
      loop idx st
  in
  loop 0 st
in

(*=== GIF parse ===*)

let rec create_image width height init =
  let line = Array.make width init in
  let image = Array.make height line in

  let rec create_line y =
    let line = Array.make width init in
    let rec create_pixel x =
      let pixel = Array.make 3 0 in
      pixel.(0) <- init.(0);
      pixel.(1) <- init.(1);
      pixel.(2) <- init.(2);
      line.(x) <- pixel
    in
    loop_times create_pixel width;
    image.(y) <- line
  in
  loop_times create_line height;
  image
in

let rec load_color_table size =
  let dummy = Array.make 3 0 in
  let table = Array.make size dummy in

  let rec load_color idx = 
    let color = Array.make 3 0 in
    color.(0) <- read_byte_unsigned();
    color.(1) <- read_byte_unsigned();
    color.(2) <- read_byte_unsigned();
    table.(idx) <- color
  in
  loop_times load_color size;
  table
in

let rec decode_image_block image gct =
  let x = read_bytes 2 in
  let y = read_bytes 2 in
  let width = read_bytes 2 in
  let height = read_bytes 2 in
  let flag = read_byte_unsigned() in
  let is_interlace = logand flag 64 in
  (* let color_table = if flag = 0 then
    gct
  else
    load_color_table (shift_left 2 flag) in *)
  let color_table = gct in
  let buf = Array.make (imul width height) 0 in

  lzw_expand buf;
  
  let rec interlace_succ j =
    if j = j / 8 * 8 then
      if j + 8 < height then j + 8 else 4
    else if j = j / 4 * 4 then
      if j + 8 < height then j + 8 else 2
    else if j = j / 2 * 2 then
      if j + 4 < height then j + 4 else 1
    else
      if j + 2 < height then j + 2 else -1
  in

  (*imageに反映させる*)
  let rec reflect idx i j =
    if idx = imul width height then
      ()
    else (
      image.(y+j).(x+i) <- color_table.(buf.(idx));
      let (i, j) = if i + 1 < width then (i + 1, j) else
        if is_interlace <> 0 then (0, interlace_succ j) else (0, j + 1) in
      (
        reflect (idx + 1) i j
      )
    )
  in

  reflect 0 0 0
in

let rec decode_block image gct =
  let sentinel = read_byte_unsigned() in
  if sentinel = 44 then decode_image_block image gct else ()
in

let rec decode _ =
  let _ = read_byte_unsigned() in (*G*)
  let _ = read_byte_unsigned() in (*I*)
  let _ = read_byte_unsigned() in (*F*)
  let _ = read_byte_unsigned() in (*version*)
  let _ = read_byte_unsigned() in (*version*)
  let _ = read_byte_unsigned() in (*version*)
  let width = read_bytes 2 in
  let height = read_bytes 2 in
  let flag = read_byte_unsigned() in
  let bgidx = read_byte_unsigned() in
  let _ = read_byte_unsigned() in (*aspect ratio*)

  let szgct = logand flag 7 in
  let szgct = shift_left 1 (szgct + 1) in
  let global_color_table = load_color_table szgct  in
  let image = create_image width height global_color_table.(bgidx) in
  decode_block image global_color_table;
  (width, height, image)
in

let rec output_ppm_header width height version =
  print_byte 80;
  print_byte (48 + version);
  print_byte 10;
  print_int width;
  print_byte 32;
  print_int height;
  print_byte 32;
  print_byte (48 + 2);
  print_byte (48 + 5);
  print_byte (48 + 5);
  print_byte 10
in

let rec output_body_3 image width height =
  let rec output_line y =
    let rec output_pixel x =
        print_int image.(y).(x).(0);
        print_byte 32;
        print_int image.(y).(x).(1);
        print_byte 32;
        print_int image.(y).(x).(2);
        print_byte 32
    in
      loop_times output_pixel width;
      print_byte 10
  in
  loop_times output_line height
in

let rec output_body_6 image width height =
  let rec output_line y =
    let rec output_pixel x =
        print_byte image.(y).(x).(0);
        print_byte image.(y).(x).(1);
        print_byte image.(y).(x).(2)
    in
      loop_times output_pixel width
  in
  loop_times output_line height
in

let rec output_body image width height version =
  if version = 3 then
    output_body_3 image width height
  else if version = 6 then
    output_body_6 image width height
  else ()
in

let (width, height, buf) = decode() in
let version = 6 in
output_ppm_header width height version;
output_body buf width height version
