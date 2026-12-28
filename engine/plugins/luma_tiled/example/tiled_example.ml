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

(* Store the single map asset handle as a resource *)
module Tilemap_resource = struct
  type t = Assets.handle

  module R = Luma.Resource.Make (struct
    type inner = t

    let name = "tilemap_resource"
  end)
end

let spawn_camera () =
  System.make_with_resources ~components:End "spawn_camera"
    ~resources:
      Ecs.Query.Resource.(
        Resource (module Tiled_plugin.R) & Resource (module Tilemap_resource.R) & End)
    (fun world cmd _ (maps, (map_handle, _)) ->
      (* Using Option.get for demo purposes only. In this case, the map is guarenteed to be Some here
         because this system will only run when the predicate Tiled_plugin.tilemaps_loaded returns true. *)
      let map_height =
        Tiled_plugin.Maps.find maps map_handle |> Option.get |> Tiled_plugin.Tilemap.pixel_height
      in
      let zoom = 2. in

      let camera_position =
        Math.Vec2.create
          (float (Luma.screen_width ()) /. (2. *. zoom))
          (float (map_height - (Luma.screen_height () / (2 * Int.of_float zoom))))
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
      | Ok handle ->
          let packed = Resource.pack (module Tilemap_resource.R) handle in
          World.add_resource Tilemap_resource.R.type_id packed world;

          world
      | Error e ->
          let msg = Format.asprintf "%a" Error.pp e in
          Luma.Log.error (fun l -> l "%s" msg);
          failwith "")

let () =
  App.create ()
  |> Luma.Plugin.add_default_plugins
  |> App.add_plugin Luma.Plugin.debug_plugin
  |> App.add_plugin Tiled_plugin.plugin
  |> App.once PostStartup (setup_tilemap ())
  |> App.once Update (spawn_camera ()) ~run_if:Tiled_plugin.tilemaps_loaded
  |> App.run
