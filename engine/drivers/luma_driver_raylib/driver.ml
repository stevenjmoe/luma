module Raylib_driver : Luma__driver.Driver.S = struct
  open Luma__math
  open Luma__core

  type camera2d = Raylib.Camera2D.t
  type camera3d = Raylib.Camera3D.t
  type colour = Raylib.Color.t
  type texture = Raylib.Texture2D.t
  type sound = Raylib.Sound.t
  type music = Raylib.Music.t

  let get_frame_time = Raylib.get_frame_time

  (** Convert an internal engine Vec3 to a Raylib Vector3 type. *)
  let to_raylib_vec3 (v : Vec3.t) = Raylib.Vector3.create v.x v.y v.z

  module Draw2d = struct
    let with_camera cam f =
      Raylib.begin_mode_2d cam;
      Fun.protect ~finally:Raylib.end_mode_2d f

    let draw_text text x y size colour = Raylib.draw_text text x y size colour

    let draw_rect rect colour =
      let rectangle =
        Raylib.Rectangle.create (Rect.x rect) (Rect.y rect) (Rect.width rect) (Rect.height rect)
      in
      let origin = Raylib.Vector2.zero () in
      Raylib.draw_rectangle_pro rectangle origin 0. colour

    let draw_rect_lines rect line colour =
      Raylib.draw_rectangle_lines_ex
        (Raylib.Rectangle.create (Rect.x rect) (Rect.y rect) (Rect.width rect) (Rect.height rect))
        line colour

    let draw_circle center_x center_y radius colour =
      Raylib.draw_circle center_x center_y radius colour

    let draw_circle_lines center_x center_y radius colour =
      Raylib.draw_circle_lines center_x center_y radius colour

    let draw_line ~start_pos_x ~start_pos_y ~end_pos_x ~end_pos_y colour =
      Raylib.draw_line start_pos_x start_pos_y end_pos_x end_pos_y colour

    let draw_capsule2d center ~half_length ~radius colour =
      let cx = center.Vec2.x in
      let cy = center.Vec2.y in

      (* middle rect (axis-aligned, vertical) *)
      let rect_pos = Raylib.Vector2.create (cx -. radius) (cy -. half_length) in
      let rect_size = Raylib.Vector2.create (radius *. 2.) (half_length *. 2.) in
      Raylib.draw_rectangle_v rect_pos rect_size colour;

      (* end circles *)
      let top = Raylib.Vector2.create cx (cy +. half_length) in
      let bot = Raylib.Vector2.create cx (cy -. half_length) in
      Raylib.draw_circle_v top radius colour;
      Raylib.draw_circle_v bot radius colour

    let draw_capsule2d_wires center ~half_length ~radius colour =
      let cx = center.Vec2.x in
      let cy = center.Vec2.y in

      (* rect outline *)
      let rect_x = cx -. radius in
      let rect_y = cy -. half_length in
      let rect_w = radius *. 2. in
      let rect_h = half_length *. 2. in
      Raylib.draw_rectangle_lines (Int.of_float rect_x) (Int.of_float rect_y) (Int.of_float rect_w)
        (Int.of_float rect_h) colour;

      (* end circles outline *)
      let top = Raylib.Vector2.create cx (cy +. half_length) in
      let bot = Raylib.Vector2.create cx (cy -. half_length) in
      Raylib.draw_circle_lines_v top radius colour;
      Raylib.draw_circle_lines_v bot radius colour
  end

  module Camera3d = struct
    let perspective ~position ~target ~up ~fov_y_degrees () =
      Raylib.Camera3D.create (to_raylib_vec3 position) (to_raylib_vec3 target) (to_raylib_vec3 up)
        fov_y_degrees Raylib.CameraProjection.Perspective
  end

  module Draw3d = struct
    let with_camera camera draw =
      Raylib.begin_mode_3d camera;
      Fun.protect ~finally:Raylib.end_mode_3d draw

    let cube ~center ~(size : Vec3.t) colour =
      Raylib.draw_cube (to_raylib_vec3 center) size.x size.y size.z colour

    let cube_wires ~center ~(size : Vec3.t) colour =
      Raylib.draw_cube_wires (to_raylib_vec3 center) size.x size.y size.z colour

    let grid ~slices ~spacing = Raylib.draw_grid slices spacing
  end

  module IO = struct
    type request =
      | Read of int * string
      | Write of string * bytes
      | Stop

    let requests = Queue.create ()
    let events = Queue.create ()
    let mutex = Mutex.create ()
    let ready = Condition.create ()
    let worker = ref None
    let next_id = ref 0

    let read_file_blocking path =
      try Ok (In_channel.with_open_bin path In_channel.input_all |> Bytes.of_string)
      with exn -> Error (Error.io_read path (Printexc.to_string exn))

    let rec work () =
      let request =
        Mutex.protect mutex (fun () ->
            while Queue.is_empty requests do
              Condition.wait ready mutex
            done;
            Queue.pop requests)
      in
      match request with
      | Stop -> ()
      | Read (id, path) ->
          let event =
            match read_file_blocking path with
            | Ok bytes -> Io.Event.File_read_ok { id; path; bytes }
            | Error err -> Io.Event.File_read_err { id; path; err }
          in
          Mutex.protect mutex (fun () -> Queue.push event events);
          work ()
      | Write (path, bytes) ->
          (try Out_channel.with_open_bin path (fun oc -> Out_channel.output_bytes oc bytes)
           with Sys_error msg -> prerr_endline msg);
          work ()

    let init () =
      Mutex.protect mutex (fun () ->
          if Option.is_none !worker then worker := Some (Thread.create work ()))

    let enqueue request =
      if Option.is_none !worker then invalid_arg "IO.init must be called before submitting requests";
      Queue.push request requests;
      Condition.signal ready

    let read_file path =
      Mutex.protect mutex (fun () ->
          incr next_id;
          enqueue (Read (!next_id, path));
          !next_id)

    let write_file path bytes =
      let request = Write (path, Bytes.copy bytes) in
      Mutex.protect mutex (fun () -> enqueue request)

    let pump () =
      let completed = Queue.create () in
      Mutex.protect mutex (fun () -> Queue.transfer events completed);
      List.of_seq (Queue.to_seq completed)

    (* The app owns the lifecycle. Stop follows all previously submitted writes. *)
    let shutdown () =
      let thread =
        Mutex.protect mutex (fun () ->
            let thread = !worker in
            if Option.is_some thread then enqueue Stop;
            worker := None;
            thread)
      in
      Option.iter Thread.join thread;
      Mutex.protect mutex (fun () -> Queue.clear events)

    let cancel (_id : int) = ()
  end

  module Window = Window
  module Camera2d = Camera
  module Input = Input

  module Colour = struct
    let rgb ~r ~g ~b = Raylib.Color.create r g b 255
    let rgba ~r ~g ~b ~a = Raylib.Color.create r g b a
    let white = Raylib.Color.white

    let from_string s =
      let s =
        if String.length s > 0 && s.[0] = '#' then String.sub s 1 (String.length s - 1) else s
      in
      match s with
      | s when String.length s = 8 ->
          let hex i = int_of_string ("0x" ^ String.sub s i 2) in
          let a = hex 0 and r = hex 2 and g = hex 4 and b = hex 6 in
          Ok (Raylib.Color.create r g b a)
      | s when String.length s = 6 ->
          let hex i = int_of_string ("0x" ^ String.sub s i 2) in
          let r = hex 0 and g = hex 2 and b = hex 4 in
          Ok (Raylib.Color.create r g b 255)
      | _ -> Error (Error.hexcode s)
  end

  module Image = struct
    type t = Raylib.Image.t

    let load_image = Raylib.load_image
    let load_image_from_memory = Raylib.load_image_from_memory
  end

  module Texture = struct
    type t = texture

    include Texture
  end

  module Text = struct end

  module Audio = struct
    let init_audio_device = Raylib.init_audio_device
    let close_audio_device = Raylib.close_audio_device

    module Sound = struct
      type t = sound

      let load_sound = Raylib.load_sound
      let play_sound sound = if Raylib.is_sound_valid sound then Raylib.play_sound sound
      let stop_sound = Raylib.stop_sound
      let pause_sound = Raylib.pause_sound
      let resume_sound = Raylib.resume_sound
      let is_sound_playing = Raylib.is_sound_playing
      let set_sound_volume = Raylib.set_sound_volume
      let set_sound_pan = Raylib.set_sound_pan
      let unload_sound = Raylib.unload_sound
    end

    module Music = struct
      type t = music

      let load_music_stream = Raylib.load_music_stream
      let is_music_ready = Raylib.is_music_valid
      let unload_music_stream = Raylib.unload_music_stream
      let play_music_stream = Raylib.play_music_stream
      let is_music_stream_playing = Raylib.is_music_stream_playing
      let update_music_stream = Raylib.update_music_stream
      let stop_music_stream = Raylib.stop_music_stream
      let pause_music_stream = Raylib.pause_music_stream
      let resume_music_stream = Raylib.resume_music_stream
      let seek_music_stream = Raylib.seek_music_stream
      let set_music_volume = Raylib.set_music_volume
      let set_music_pan = Raylib.set_music_pan
      let get_music_time_length = Raylib.get_music_time_length
      let get_music_time_played = Raylib.get_music_time_played
    end
  end

  module UI = struct
    open Raylib

    type _win = {
      x : float;
      y : float;
      w : float;
      h : float;
      mutable cursor_y : float;
      title : string;
    }

    let win_stack : _win list ref = ref []
    let window_open : (string, bool) Hashtbl.t = Hashtbl.create 16
    let title_bar_h = 28.0
    let pad_x = 8.0
    let line_h = 18.0
    let line_gap = 2.0

    let begin_window ~title ?pos ?size () =
      let x = Option.map (fun (v : Vec2.t) -> v.x) pos |> Option.value ~default:20. in
      let y = Option.map (fun (v : Vec2.t) -> v.y) pos |> Option.value ~default:20. in
      let w = Option.map (fun (v : Vec2.t) -> v.x) size |> Option.value ~default:360. in
      let h = Option.map (fun (v : Vec2.t) -> v.y) size |> Option.value ~default:220. in
      let rect = Rectangle.create x y w h in

      let active = Option.value (Hashtbl.find_opt window_open title) ~default:true in
      if not active then false
      else
        let closed = Raygui.window_box rect title in
        if closed then Hashtbl.replace window_open title false;

        let wctx = { x; y; w; h; cursor_y = y +. title_bar_h; title } in
        win_stack := wctx :: !win_stack;
        true

    let end_window () = match !win_stack with _ :: rest -> win_stack := rest | [] -> ()

    let text s =
      match !win_stack with
      | [] -> ()
      | w ->
          let w = List.hd w in
          let label_bounds =
            Rectangle.create (w.x +. pad_x) w.cursor_y (w.w -. (2.0 *. pad_x)) line_h
          in
          Raygui.label label_bounds s;
          w.cursor_y <- w.cursor_y +. line_h +. line_gap
  end

  module Debug_draw = struct
    type space =
      [ `World
      | `Screen
      ]

    let line _space ~p0:_ ~p1:_ ~colour:_ = ()
  end
end

include Raylib_driver
