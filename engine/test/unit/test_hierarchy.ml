open Alcotest
open Luma__ecs
open Hierarchy

let world () =
  Luma__app.App.create () |> Luma__runtime.Runtime.Hierarchy.plugin |> Luma__app.App.world

let spawn_child cmd parent =
  Command.spawn cmd [ Component.component (module ChildOf.C) (ChildOf.create parent) ]

let has_children w entity = World.has_component w (module Children.C) entity

let fifo () =
  let w = world () in
  let cmd = World.commands w in
  let entity = Command.spawn cmd [] in
  Command.despawn cmd entity;
  World.flush_commands w;

  check bool "spawn precedes despawn" false (World.has_entity w entity)

let remove_children () =
  let w = world () in
  let cmd = World.commands w in
  let parent = Command.spawn cmd [] in
  let a = spawn_child cmd parent in
  let b = spawn_child cmd parent in

  World.flush_commands w;
  check bool "parent gained Children" true (has_children w parent);

  Command.despawn cmd a;
  World.flush_commands w;
  check bool "sibling still attached" true (has_children w parent);

  Command.remove cmd b ChildOf.C.id;
  World.flush_commands w;

  check bool "empty Children removed" false (has_children w parent);
  check bool "detached child survives" true (World.has_entity w b)

let reparent () =
  let w = world () in
  let cmd = World.commands w in
  let a = Command.spawn cmd [] in
  let b = Command.spawn cmd [] in
  let child = spawn_child cmd a in

  World.flush_commands w;
  Command.insert cmd child (module ChildOf.C) (ChildOf.create b);
  World.flush_commands w;

  check bool "old parent cleared" false (has_children w a);
  check bool "new parent indexed" true (has_children w b);

  Command.despawn cmd a;
  World.flush_commands w;
  check bool "child survives old parent" true (World.has_entity w child);

  Command.despawn cmd b;
  World.flush_commands w;
  check bool "child follows new parent" false (World.has_entity w child)

let despawn_subtree () =
  let w = world () in
  let cmd = World.commands w in
  let root = Command.spawn cmd [] in
  let branch = spawn_child cmd root in
  let sibling = spawn_child cmd root in
  let leaf = spawn_child cmd branch in
  let grandchild = spawn_child cmd leaf in

  World.flush_commands w;
  Command.despawn cmd branch;
  World.flush_commands w;

  List.iter
    (fun e -> check bool "descendant removed" false (World.has_entity w e))
    [ branch; leaf; grandchild ];

  check bool "root survives" true (World.has_entity w root);
  check bool "sibling survives" true (World.has_entity w sibling);

  Command.despawn cmd root;
  World.flush_commands w;
  check bool "remaining child removed" false (World.has_entity w sibling)

let tests =
  ( "hierarchy",
    [
      test_case "commands execute in FIFO order" `Quick fifo;
      test_case "despawn and detach clean up Children" `Quick remove_children;
      test_case "reparent updates both parents" `Quick reparent;
      test_case "despawn cascades only through the selected subtree" `Quick despawn_subtree;
    ] )
