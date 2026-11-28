{ root, ... }: {
  settings = {
    aliases = [ ];
    block_normal_config = true;
    compile_generated_lua = true;
    config_directory = root + "/src";
    dont_link = true;
    info_plugin_name = "nix-info";
  };
}
