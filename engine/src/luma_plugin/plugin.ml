open Luma__driver
open Luma__image
open Luma__scene
open Luma__render
open Luma__window
open Luma__input
open Luma__time
open Luma__audio
open Luma__debug
open Luma__runtime

module type Config = sig
  type t
  type window
  type assets

  val default : unit -> t
  val window : t -> window
  val assets : t -> assets
  val create_assets : string -> assets
  val create : ?window:window -> ?assets:assets -> unit -> t
end

module type S = sig
  type window
  type assets
  type config
  type app

  module Config : Config with type window = window and type assets = assets and type t = config

  val asset_plugin : ?config:assets -> app -> app
  val window_plugin : ?config:window -> app -> app
  val time_plugin : app -> app
  val input_plugin : app -> app
  val audio_plugin : app -> app
  val debug_plugin : app -> app
  val texture_plugin : app -> app
  val scene_plugin : app -> app
  val render_plugin : app -> app
  val serializers_plugin : app -> app
  val type_register_plugin : app -> app
  val default_config : unit -> config
  val add_default_plugins : ?config:config -> app -> app
end

module Make
    (D : Driver.S)
    (Window : Window.S)
    (Renderer : Render.Renderer)
    (Input : Input.S)
    (Time : Time.PLUGIN)
    (Audio : Audio.S)
    (Texture : Texture.S)
    (Scene : Scene.S)
    (Debug : Debug.S) :
  S
    with type window = Window.Window_config.t
     and type assets = Runtime.Assets.config
     and type app = Luma__app.App.t = struct
  module Config :
    Config with type window = Window.Window_config.t and type assets = Runtime.Assets.config =
  struct
    type window = Window.Window_config.t
    type assets = Runtime.Assets.config

    type t = {
      window : window;
      assets : assets;
    }

    let default () : t =
      { window = Window.Window_config.default (); assets = Runtime.Assets.default_config () }

    let create
        ?(window = Window.Window_config.default ())
        ?(assets = Runtime.Assets.default_config ())
        () =
      { window; assets }

    let create_assets = Runtime.Assets.config_for_root
    let window c = c.window
    let assets c = c.assets
  end

  type config = Config.t
  type window = Config.window
  type assets = Runtime.Assets.config
  type app = Luma__app.App.t

  let asset_plugin = Runtime.Assets.plugin
  let hierarchy_plugin = Runtime.Hierarchy.plugin
  let window_plugin = Window.plugin
  let time_plugin = Time.plugin
  let input_plugin = Input.Keyboard.plugin
  let audio_plugin = Audio.plugin
  let debug_plugin = Debug.add_plugin
  let texture_plugin = Texture.add_plugin
  let scene_plugin = Scene.add_plugin
  let render_plugin = Renderer.plugin
  let serializers_plugin = Plugins.Serializer.serializers_plugin
  let type_register_plugin = Plugins.Type_register.apply
  let default_config () : config = Config.default ()

  let add_default_plugins ?(config : config = default_config ()) app =
    let plugins = Luma__app.App.plugins app in
    let plugins =
      [
        hierarchy_plugin;
        input_plugin;
        audio_plugin;
        window_plugin ~config:(Config.window config);
        time_plugin;
        asset_plugin ~config:(Config.assets config);
        texture_plugin;
        serializers_plugin;
        scene_plugin;
        render_plugin;
        type_register_plugin;
      ]
      @ plugins
    in
    List.fold_right (fun p a -> p a) plugins app |> Luma__app.App.clear_plugins
end
