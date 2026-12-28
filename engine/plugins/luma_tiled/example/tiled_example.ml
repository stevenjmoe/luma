module L = Luma.Make (Luma_driver_raylib.Driver)
module Physics_plugin = Luma_physics.Physics.Make (L)
module Tiled_plugin = Luma_tiled.Tiled.Make (L)

module Luma = struct
  include Luma
  include L
end

open Luma
open Luma.Ecs
open Luma_physics

type game_state =
  | Loading_tilemaps
  | Loaded_tilemaps

module Game_state = Luma.State.Make (struct
  type inner = game_state
end)

let spawn_camera () =
  System.make_with_resources ~components:End "spawn_camera"
    ~resources:Ecs.Query.Resource.(Resource (module Tiled_plugin.R) & End)
    (fun world cmd _ (maps, _) ->
      let open Luma_tiled.Map in
      let open Tiled_plugin in
      let x = Hashtbl.to_seq maps in
      let zoom = 2. in
      let map_height = 320. in

      let camera_position =
        Math.Vec2.create
          (float (Luma.screen_width ()) /. (2. *. zoom))
          (map_height -. (float (Luma.screen_height ()) /. (2. *. zoom)))
      in

      let camera = L.Camera.make ~target:camera_position ~rotation:0. ~zoom () in
      Ecs.Command.spawn ~name:"Default camera" cmd [ Component.component (module Camera.C) camera ]
      |> ignore;

      world)

let setup_tilemap () =
  System.make_with_resources ~components:End
    ~resources:Ecs.Query.Resource.(Resource (module Tiled_plugin.R) & End)
    "setup_tilemap"
    (fun world _ _ (maps, _) ->
      match Tiled_plugin.add world "luma_example.tmj" (Math.Vec2.create 0. 0.) 1. 1 maps with
      | Ok handle -> world
      | Error e ->
          let msg = Format.asprintf "%a" Error.pp e in
          Luma.Log.error (fun l -> l "%s" msg);
          failwith "")

let tilemaps_loaded () =
  System.make ~components:End "tilemaps_loaded" (fun world cmd _ ->
      if Tiled_plugin.tilemaps_loaded world then
        State.queue_state (module Game_state) Loaded_tilemaps world
      else world)

let () =
  App.create ()
  |> Luma.Plugin.add_default_plugins
  |> App.add_plugin Luma.Plugin.debug_plugin
  |> App.add_plugin Tiled_plugin.plugin
  |> App.init_state (module Game_state) Loading_tilemaps
  |> App.once PostStartup (setup_tilemap ())
  |> App.on PostStartup (tilemaps_loaded ())
  |> App.once Update (spawn_camera ()) ~run_if:Tiled_plugin.tilemaps_loaded
  |> App.run
