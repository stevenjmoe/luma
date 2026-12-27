open Luma__asset
open Luma__app
open Luma__resource
open Luma__ecs

module Assets = struct
  type config = { resolve_path : string -> string }

  let config_for_root root = { resolve_path = Filename.concat root }

  let default_config () =
    let exe = Sys.executable_name in
    let exe = if Filename.is_relative exe then Filename.concat (Sys.getcwd ()) exe else exe in
    let root = Filename.concat (Filename.dirname exe) "assets" in

    config_for_root root

  let plugin ?(config : config = default_config ()) app =
    let world = App.world app in
    let assets = Assets.create () in
    let packed_assets = Resource.pack (module Assets.R) assets in
    let asset_server = Server.create ~resolve_path:config.resolve_path assets in
    let packed_asset_server = Resource.pack (module Server.R) asset_server in

    Server.run_loader_hooks asset_server;

    world |> World.add_resource Assets.R.type_id packed_assets;
    world |> World.add_resource Server.R.type_id packed_asset_server;

    app
end

module Hierarchy = struct
  let plugin app =
    let world = App.world app in

    World.register_component ~hooks:Luma__ecs.Hierarchy.child_of_hooks
      (module Luma__ecs.Hierarchy.ChildOf.C)
      world;

    World.register_component ~hooks:Luma__ecs.Hierarchy.children_hooks
      (module Luma__ecs.Hierarchy.Children.C)
      world;

    app
end
