open Alcotest
open Luma__app
open Luma__ecs
open Luma__math
open Luma__resource
open Luma__time
open Luma__transform
open Luma_physics
module L = Luma.Make (Luma_driver_raylib.Driver)
module Physics_plugin = Plugin.Make (L)

let independent_velocities () =
  let circle = Rigid_body.create_circle Dynamic (Vec2.zero ()) 1. in
  let box = Rigid_body.create_box Dynamic (Vec2.zero ()) (Vec2.splat 1.) in
  circle.vel.x <- 42.;
  check (float 0.) "box velocity" 0. box.vel.x;
  check (float 0.) "fresh zero" 0. (Vec2.zero ()).x

let same_frame () =
  let world_config = Config.create ~gravity:(Vec2.create 0. 10.) () in
  let app = App.create () |> Physics_plugin.plugin ~world_config in
  let w = App.world app in
  let time : Time.t = { dt = 0.01; elapsed = 0.01 } in

  World.add_resource Time.R.type_id (Resource.pack (module Time.R) time) w;

  let rb = Rigid_body.create_circle ~mass:1. Dynamic (Vec2.create 10. 10.) 1. in
  let transform = Transform.create () in

  World.add_entity_with_components w
    [ Component.pack (module Rigid_body.C) rb; Component.pack (module Transform.C) transform ]
  |> ignore;

  (* Exercise the plugin's actual scheduling without opening a window. *)
  let run stage = Scheduler.run_stage stage (App.scheduler app) w |> ignore in

  run PreUpdate;
  run Update;
  run PostUpdate;

  let store =
    World.get_resource_exn w Rb_store.R.type_id
    |> Resource.unpack (module Rb_store.R)
    |> Result.get_ok
  in
  let y = Rb_store.pos_y store 0 in

  check bool "gravity moved the body" true (y > 10.);
  check (float 1e-9) "body position" y rb.pos.y;
  check (float 1e-9) "body velocity" (Rb_store.vel_y store 0) rb.vel.y;
  check (float 1e-9) "render position" y transform.position.y

let tests =
  ( "sync",
    [
      test_case "rigid bodies own their velocities" `Quick independent_velocities;
      test_case "body and transform match the first simulation step" `Quick same_frame;
    ] )
