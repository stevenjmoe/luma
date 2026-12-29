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
module Level = Luma.Resource.Make (struct
  type inner = Assets.handle

  let name = "level"
end)

let spawn_player () =
  System.make_with_resources ~components:End
    ~resources:Ecs.Query.Resource.(Resource (module Level) & Resource (module Asset_server.R) & End)
    "spawn_player"
    (fun world cmd _ (level, (asset_server, _)) ->
      let spawn_location =
        match Tiled_plugin.Tilemap.find_objects ~type_:"PlayerSpawn" world level with
        | Some [ spawn ] -> spawn
        | _ -> failwith "Expected one spawn location"
      in
      let sprite_asset =
        Asset_server.load_exn (module L.Image.Texture.A) asset_server "smiley.png"
      in
      let position = Luma.Math.Vec3.create spawn_location.x spawn_location.y 0. in
      let scale = Luma.Math.Vec3.create 0.5 0.5 1. in
      let trans = Luma.Transform.create ~position ~rotation:0. ~scale () in

      let sprite = Sprite.from_image sprite_asset in
      Ecs.Command.spawn ~name:"sprite" cmd
        [
          Ecs.Component.component (module Transform.C) trans;
          Ecs.Component.component (module Sprite.C) sprite;
        ]
      |> ignore;

      world)

let spawn_camera () =
  System.make_with_resources ~components:End "spawn_camera"
    ~resources:Ecs.Query.Resource.(Resource (module Tiled_plugin.R) & Resource (module Level) & End)
    (fun world cmd _ (maps, (level, _)) ->
      let map =
        match Tiled_plugin.Maps.find maps level with
        | Some m -> m
        | None -> failwith "Expected the level tilemap to be loaded"
      in

      let map_height = float (Tiled_plugin.Tilemap.pixel_height map) in
      let zoom = 2. in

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
      match Tiled_plugin.add world "luma_example.tmj" (Math.Vec2.create 100. 0.) 1. 1 maps with
      | Ok handle ->
          let packed = Resource.pack (module Level) handle in
          World.add_resource Level.type_id packed world;

          world
      | Error e ->
          let msg = Format.asprintf "%a" Error.pp e in
          Luma.Log.error (fun l -> l "%s" msg);
          failwith msg)

let () =
  App.create ()
  |> Luma.Plugin.add_default_plugins
  |> App.add_plugin Luma.Plugin.debug_plugin
  |> App.add_plugin Tiled_plugin.plugin
  |> Physics_plugin.plugin
  |> App.on PostStartup (setup_tilemap ())
  |> App.once Update (spawn_player ()) ~run_if:Tiled_plugin.tilemaps_loaded
  |> App.once Update (spawn_camera ()) ~run_if:Tiled_plugin.tilemaps_loaded
  |> App.run
