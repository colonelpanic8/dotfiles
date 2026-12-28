{
  inputs,
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.myModules.nixified-ai;
  system = pkgs.stdenv.hostPlatform.system;
  comfyuiOutputDirectory = "/srv/comfyui-output";

  nixifiedAiComfyuiModule = import (inputs.nixified-ai + "/flake-modules/projects/comfyui/module.nix") {
    overlays = patchedNixifiedAiOverlays;
  };

  patchedNixifiedAiOverlays = [
    patchedNixifiedAiComfyuiOverlay
    inputs.nixified-ai.overlays.models
    inputs.nixified-ai.overlays.fetchers
  ];

  patchedNixifiedAiComfyuiOverlay = final: prev: let
    upstream = inputs.nixified-ai.overlays.comfyui final prev;
  in
    (builtins.removeAttrs upstream ["python3Packages" "comfyuiPackages"])
    // {
      comfyuiPackages =
        upstream.comfyuiPackages
        // {
          # nixpkgs' pythonMetadataCheckPhase rejects the hardcoded 0.1.0 version
          # in comfyui-frontend-package's pyproject.toml and the non-wheel comfyui
          # application package that ships no .dist-info metadata.
          comfyui-frontend-package = upstream.comfyuiPackages.comfyui-frontend-package.overridePythonAttrs (_: {
            dontCheckPythonMetadata = true;
          });
          comfyui-unwrapped = upstream.comfyuiPackages.comfyui-unwrapped.overridePythonAttrs (_: {
            dontCheckPythonMetadata = true;
          });
        };
      python3Packages = prev.python3Packages.overrideScope (
        python-final: python-prev: let
          extraPackages = final.lib.packagesFromDirectoryRecursive {
            inherit (python-final) callPackage;
            directory = inputs.nixified-ai + "/flake-modules/packages";
          };
          packagesAlreadyInPrev =
            builtins.filter (name: python-prev ? ${name}) (builtins.attrNames extraPackages);
          nixifiedExtraPackages = builtins.removeAttrs extraPackages packagesAlreadyInPrev;
        in
          nixifiedExtraPackages
          // {
            tokenizers = python-prev.tokenizers.overrideAttrs (old: {
              nativeBuildInputs = (old.nativeBuildInputs or []) ++ [final.clang];
              env =
                (old.env or {})
                // {
                  CC = "${final.clang}/bin/clang";
                  HOST_CC = "${final.clang}/bin/clang";
                  CC_x86_64_unknown_linux_gnu = "${final.clang}/bin/clang";
                  CFLAGS = "-O2";
                };
            });
          }
      );
    };

  qwenImage21OmniVariants = {
    "qwen-image-2.1-omni-v0.2-Q8_0.gguf" = {
      url = "https://huggingface.co/chatrlabs/Qwen-Image-2.1-Uncensored-Omni-Quantized/resolve/main/omni_v0.2/qwen-image-2.1-omni-v0.2-Q8_0.gguf";
      hash = "sha256-xpUW66rPQOuTxCvv0QZuiJCqsehjBREIJIZaWGndMWM=";
      sha256Hex = "c69516ebaacf40eb93c42befd1066e8890aab1e86305110824865a5869dd3163";
    };
    "qwen-image-2.1-omni-v0.2-Q4_K_M.gguf" = {
      url = "https://huggingface.co/chatrlabs/Qwen-Image-2.1-Uncensored-Omni-Quantized/resolve/main/omni_v0.2/qwen-image-2.1-omni-v0.2-Q4_K_M.gguf";
      hash = "sha256-qp2QOeI55aDYHlZg4bxDdMwB9lp/3OyWOIsXDUjpagM=";
      sha256Hex = "aa9d9039e239e5a0d81e5660e1bc4374cc01f65a7fdcec96388b170d48e96a03";
    };
  };

  selectedQwenImage21Omni = qwenImage21OmniVariants.${cfg.qwenImage21Model};

  managedModelSpecs = [
    {
      subdir = "checkpoints";
      name = "Qwen-Rapid-AIO-NSFW-v23.safetensors";
      url = "https://huggingface.co/Phr00t/Qwen-Image-Edit-Rapid-AIO/resolve/main/v23/Qwen-Rapid-AIO-NSFW-v23.safetensors";
      hash = "sha256-/bkZ/IG+pj8TdZln/JLJEYFC5ccNTmeVGZIzo17vojM=";
      sha256Hex = "fdb919fc81bea63f13759967fc92c9118142e5c70d4e6795199233a35eefa233";
    }
    {
      subdir = "diffusion_models";
      name = "PornMaster_Flux2Klein_v4_Turbo_Q4_K.gguf";
      url = "https://huggingface.co/rectangleworm/PornMaster_Klein-9b/resolve/main/unet/turbo/PornMaster_Flux2Klein_v4_Turbo_Q4_K.gguf";
      hash = "sha256-jQiw0zrRaH7H+g2dM631xc/qZWWKSZoi5Mp4sLcziXk=";
      sha256Hex = "8d08b0d33ad1687ec7fa0d9d33adf5c5cfea65658a499a22e4ca78b0b7338979";
    }
    {
      subdir = "text_encoders";
      name = "Qwen3-VL-8B-Q4_K_S.gguf";
      url = "https://huggingface.co/rectangleworm/PornMaster_Klein-9b/resolve/main/text_encoders/Qwen3-VL-8B-Q4_K_S.gguf";
      hash = "sha256-yXe+m5+bim0CWTbo6gOW5FAFnUXgyKzjKZwQsWaKP7o=";
      sha256Hex = "c977be9b9f9b8a6d025936e8ea0396e450059d45e0c8ace3299c10b1668a3fba";
    }
    {
      subdir = "vae";
      name = "full_encoder_small_decoder.safetensors";
      url = "https://huggingface.co/rectangleworm/PornMaster_Klein-9b/resolve/main/vae/full_encoder_small_decoder.safetensors";
      hash = "sha256-6kJz8C0fr7+OHRws9gGO2HSGUusL808t2RFx8W8Vq2I=";
      sha256Hex = "ea4273f02d1fafbf8e1d1c2cf6018ed8748652eb0bf34f2dd91171f16f15ab62";
    }
    {
      subdir = "diffusion_models";
      name = cfg.qwenImage21Model;
      url = selectedQwenImage21Omni.url;
      hash = selectedQwenImage21Omni.hash;
      sha256Hex = selectedQwenImage21Omni.sha256Hex;
    }
    {
      subdir = "loras";
      name = "chatrlabs-omni-turbo-v0.2-8step-fp32.safetensors";
      url = "https://huggingface.co/chatrlabs/Qwen-Image-2.1-Uncensored-Omni-Quantized/resolve/main/omni_v0.2/chatrlabs-omni-turbo-v0.2-8step-fp32.safetensors";
      hash = "sha256-zD7enqnHPzfFmaHePxlAbFokPqBkal7+cSPVro6MKqQ=";
      sha256Hex = "cc3ede9ea9c73f37c599a1de3f19406c5a243ea0646a5efe7123d5ae8e8c2aa4";
    }
    {
      subdir = "loras";
      name = "chatrlabs-omni-turbo-v0.2-4step-fp32.safetensors";
      url = "https://huggingface.co/chatrlabs/Qwen-Image-2.1-Uncensored-Omni-Quantized/resolve/main/omni_v0.2/chatrlabs-omni-turbo-v0.2-4step-fp32.safetensors";
      hash = "sha256-5XjqtQUVmdUjHKEeZpU4bWBNc3syS0kUCiBud4kKfkc=";
      sha256Hex = "e578eab5051599d5231ca11e6695386d604d737b324b49140a206e77890a7e47";
    }
    {
      subdir = "text_encoders";
      name = "qwen3vl_8b_w4a8.safetensors";
      url = "https://huggingface.co/Comfy-Org/Qwen-Image-2.1/resolve/main/text_encoders/qwen3vl_8b_w4a8.safetensors";
      hash = "sha256-d1RCXlXnvqK/3k3eWaTMI2y0Tl7pwhXqZu+NRwEoJOs=";
      sha256Hex = "7754425e55e7bea2bfde4dde59a4cc236cb44e5ee9c215ea66ef8d47012824eb";
    }
    {
      subdir = "vae";
      name = "qwen_image_2.1_vae_bf16.safetensors";
      url = "https://huggingface.co/Comfy-Org/Qwen-Image-2.1/resolve/main/vae/qwen_image_2.1_vae_bf16.safetensors";
      hash = "sha256-uyH3RzBR4aw2hRXdPy4VzUTXoRdI7ogj4d3KPkh2t8k=";
      sha256Hex = "bb21f7473051e1ac368515dd3f2e15cd44d7a11748ee8823e1ddca3e4876b7c9";
    }
  ];

  storeModels = map (spec:
    pkgs.fetchurl {
      inherit (spec) name url hash;
      passthru = {
        comfyui.installPaths = [spec.subdir];
      };
    })
  managedModelSpecs;

  extraModelPathsYaml = pkgs.writeText "comfyui-extra-model-paths.yaml" ''
    external_models:
      base_path: ${cfg.modelsDir}
      checkpoints: checkpoints
      diffusion_models: diffusion_models
      unet: diffusion_models
      loras: loras
      text_encoders: text_encoders
      clip: text_encoders
      vae: vae
  '';

  syncModelsScript = pkgs.writeShellScript "comfyui-sync-models" ''
    set -euo pipefail
    models_dir=${lib.escapeShellArg cfg.modelsDir}
    mkdir -p "$models_dir"/{checkpoints,diffusion_models,loras,text_encoders,vae}
    chmod 755 "$models_dir" "$models_dir"/{checkpoints,diffusion_models,loras,text_encoders,vae}

    sync_model() {
      local rel="$1"
      local url="$2"
      local expected="$3"
      local target="$models_dir/$rel"
      if [ -f "$target" ]; then
        return 0
      fi
      echo "Fetching missing ComfyUI model: $rel"
      rm -f "''${target}.part"
      ${pkgs.curl}/bin/curl -fL --retry 3 -o "''${target}.part" "$url"
      echo "''${expected}  ''${target}.part" | ${pkgs.coreutils}/bin/sha256sum -c -
      chmod 644 "''${target}.part"
      mv "''${target}.part" "$target"
    }

    ${lib.concatMapStringsSep "\n" (spec: "sync_model ${lib.escapeShellArg "${spec.subdir}/${spec.name}"} ${lib.escapeShellArg spec.url} ${lib.escapeShellArg spec.sha256Hex}") managedModelSpecs}
  '';

  qwenRapidAioWorkflow =
    pkgs.runCommand "qwen-rapid-aio-v23-nsfw-workflow.json" {
      nativeBuildInputs = [pkgs.jq];
      src = pkgs.fetchurl {
        name = "Qwen-Rapid-AIO.json";
        url = "https://huggingface.co/Phr00t/Qwen-Image-Edit-Rapid-AIO/resolve/main/Qwen-Rapid-AIO.json";
        hash = "sha256-oLAF49cJuiQFoPfH2LW2HLHoN9py2REL9i/z/q4ijec=";
      };
    } ''
      jq '
        (.nodes[] | select(.type == "CheckpointLoaderSimple") | .widgets_values[0]) = "Qwen-Rapid-AIO-NSFW-v23.safetensors"
        | (.nodes[] | select(.id == 6)) |= (
            .type = "SaveImage"
            | .title = "Save Output Image (always)"
            | .size = [320, 346]
            | .outputs = [
                {"name": "images", "type": "IMAGE", "links": null}
              ]
            | .widgets_values = ["qwen-rapid-aio-nsfw/qwen_edit"]
            | .properties = {"Node name for S&R": "SaveImage"}
          )
        | (.nodes[] | select(.id == 7) | .title) = "Input Image 1"
        | (.nodes[] | select(.id == 8) | .title) = "Optional Input Image 2"
        | (.nodes[] | select(.id == 7) | .outputs[0].links) |= ((. // []) + [19])
        | (.nodes[] | select(.id == 9) | .inputs) = [
            {"name": "width", "type": "INT", "link": 23},
            {"name": "height", "type": "INT", "link": 27}
          ]
        | (.nodes[] | select(.id == 9) | .pos) = [110, 1040]
        | (.nodes[] | select(.id == 9) | .widgets_values) = [768, 768, 1]
        | .nodes += [
            {
              "id": 10,
              "type": "GetImageSize",
              "pos": [-565.0, 735.0],
              "size": [210.0, 82.0],
              "flags": {},
              "order": 8,
              "mode": 0,
              "inputs": [
                {"name": "image", "type": "IMAGE", "link": 19}
              ],
              "outputs": [
                {"name": "width", "type": "INT", "links": [21]},
                {"name": "height", "type": "INT", "links": [25]},
                {"name": "batch_size", "type": "INT", "links": null}
              ],
              "properties": {
                "Node name for S&R": "GetImageSize"
              },
              "widgets_values": []
            },
            {
              "id": 11,
              "type": "PrimitiveBoolean",
              "pos": [-565, 850],
              "size": [270, 110],
              "flags": {},
              "order": 9,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "BOOLEAN",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "BOOLEAN",
                  "name": "BOOLEAN",
                  "type": "BOOLEAN",
                  "links": [22]
                }
              ],
              "title": "Use Original Image Width?",
              "properties": {
                "Node name for S&R": "PrimitiveBoolean",
                "cnr_id": "comfy-core",
                "ver": "0.26.1"
              },
              "widgets_values": [true]
            },
            {
              "id": 12,
              "type": "PrimitiveInt",
              "pos": [-565, 990],
              "size": [270, 110],
              "flags": {},
              "order": 10,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "INT",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "INT",
                  "name": "INT",
                  "type": "INT",
                  "links": [20]
                }
              ],
              "title": "Custom Width (multiple of 16)",
              "properties": {
                "Node name for S&R": "PrimitiveInt",
                "cnr_id": "comfy-core",
                "ver": "0.26.1"
              },
              "widgets_values": [768, "fixed"]
            },
            {
              "id": 13,
              "type": "PrimitiveInt",
              "pos": [-565, 1270],
              "size": [270, 110],
              "flags": {},
              "order": 11,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "INT",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "INT",
                  "name": "INT",
                  "type": "INT",
                  "links": [24]
                }
              ],
              "title": "Custom Height (multiple of 16)",
              "properties": {
                "Node name for S&R": "PrimitiveInt",
                "cnr_id": "comfy-core",
                "ver": "0.26.1"
              },
              "widgets_values": [768, "fixed"]
            },
            {
              "id": 14,
              "type": "ComfySwitchNode",
              "pos": [-240, 930],
              "size": [270, 130],
              "flags": {},
              "order": 12,
              "mode": 0,
              "inputs": [
                {"localized_name": "on_false", "name": "on_false", "type": "*", "link": 20},
                {"localized_name": "on_true", "name": "on_true", "type": "*", "link": 21},
                {
                  "localized_name": "switch",
                  "name": "switch",
                  "type": "BOOLEAN",
                  "widget": {"name": "switch"},
                  "link": 22
                }
              ],
              "outputs": [
                {"localized_name": "output", "name": "output", "type": "*", "links": [23]}
              ],
              "title": "Width: Custom / Original",
              "properties": {
                "Node name for S&R": "ComfySwitchNode",
                "cnr_id": "comfy-core",
                "ver": "0.26.1"
              },
              "widgets_values": [false]
            },
            {
              "id": 15,
              "type": "ComfySwitchNode",
              "pos": [-240, 1210],
              "size": [270, 130],
              "flags": {},
              "order": 14,
              "mode": 0,
              "inputs": [
                {"localized_name": "on_false", "name": "on_false", "type": "*", "link": 24},
                {"localized_name": "on_true", "name": "on_true", "type": "*", "link": 25},
                {
                  "localized_name": "switch",
                  "name": "switch",
                  "type": "BOOLEAN",
                  "widget": {"name": "switch"},
                  "link": 26
                }
              ],
              "outputs": [
                {"localized_name": "output", "name": "output", "type": "*", "links": [27]}
              ],
              "title": "Height: Custom / Original",
              "properties": {
                "Node name for S&R": "ComfySwitchNode",
                "cnr_id": "comfy-core",
                "ver": "0.26.1"
              },
              "widgets_values": [false]
            },
            {
              "id": 16,
              "type": "PrimitiveBoolean",
              "pos": [-565, 1130],
              "size": [270, 110],
              "flags": {},
              "order": 13,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "BOOLEAN",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "BOOLEAN",
                  "name": "BOOLEAN",
                  "type": "BOOLEAN",
                  "links": [26]
                }
              ],
              "title": "Use Original Image Height?",
              "properties": {
                "Node name for S&R": "PrimitiveBoolean",
                "cnr_id": "comfy-core",
                "ver": "0.26.1"
              },
              "widgets_values": [true]
            }
          ]
        | .links += [
            [19, 7, 0, 10, 0, "IMAGE"],
            [20, 12, 0, 14, 0, "INT"],
            [21, 10, 0, 14, 1, "INT"],
            [22, 11, 0, 14, 2, "BOOLEAN"],
            [23, 14, 0, 9, 0, "INT"],
            [24, 13, 0, 15, 0, "INT"],
            [25, 10, 1, 15, 1, "INT"],
            [26, 16, 0, 15, 2, "BOOLEAN"],
            [27, 15, 0, 9, 1, "INT"]
          ]
        | .last_node_id = 16
        | .last_link_id = 27
        | .extra.ds = {"scale": 0.82, "offset": [780, 50]}
      ' "$src" > "$out"
    '';

  pornMasterFlux2KleinWorkflow =
    pkgs.runCommand "pornmaster-flux2-klein-9b-v4-turbo-q4-image-edit.json" {
      nativeBuildInputs = [pkgs.jq];
      src = pkgs.fetchurl {
        name = "PornMaster_F2k_9B_turbo_Single-image-editing_Automatic_V1_2026_05_27.json";
        url = "https://huggingface.co/rectangleworm/PornMaster_Klein-9b/resolve/main/example_workflows/PornMaster_F2k_9B_turbo_Single-image-editing_Automatic_V1_2026_05_27.json";
        hash = "sha256-9xtizU41xEBV4Kpkr/VoysF+yfuyqy8vCDqLiOh11sQ=";
      };
    } ''
      jq '
        (.nodes[] | select(.id == 100)) |= (
          .type = "UnetLoaderGGUF"
          | .widgets_values = ["PornMaster_Flux2Klein_v4_Turbo_Q4_K.gguf"]
          | .properties = {
              "Node name for S&R": "UnetLoaderGGUF",
              "cnr_id": "comfyui-gguf"
            }
        )
        | (.nodes[] | select(.id == 1)) |= (
            .type = "CLIPLoaderGGUF"
            | .widgets_values = ["Qwen3-VL-8B-Q4_K_S.gguf", "flux2"]
            | .properties = {
                "Node name for S&R": "CLIPLoaderGGUF",
                "cnr_id": "comfyui-gguf"
              }
          )
        | (.nodes[] | select(.id == 180) | .widgets_values) = ["full_encoder_small_decoder.safetensors"]
        | (.nodes[] | select(.id == 185) | .widgets_values) = [
            "Redraw image 1 according to the following instruction while preserving identity, age, pose, camera angle, framing, and background unless explicitly changed: describe the desired edit here. All depicted people are consenting adults."
          ]
        | (.nodes[] | select(.id == 16) | .widgets_values) = [2]
        | (.nodes[] | select(.id == 11) | .widgets_values) = ["nearest-exact", 1, 1]
        | (.nodes[] | select(.id == 201) | .widgets_values) = ["pornmaster-flux2-klein/edit"]
        | (.nodes[] | select(.id == 100) | .outputs[0].links) = [694]
        | (.nodes[] | select(.id == 179) | .outputs[0].links) = [699]
        | (.nodes[] | select(.id == 11) | .outputs[0].links) = [538, 649]
        | .nodes |= map(
            .id as $id
            | select(([237, 249, 251, 252, 255] | index($id)) | not)
          )
        | .links |= map(
            .[0] as $id
            | select(([697, 698, 701, 706, 707] | index($id)) | not)
            | if .[0] == 694 then [694, 100, 0, 16, 0, "MODEL"]
              elif .[0] == 699 then [699, 179, 0, 201, 0, "IMAGE"]
              else .
              end
          )
        | .extra.ds = {"scale": 0.72, "offset": [420, 40]}
      ' "$src" > "$out"
    '';

  pornMasterFlux2KleinDimensionsWorkflow =
    pkgs.runCommand "pornmaster-flux2-klein-9b-v4-turbo-q4-copy-or-custom-dimensions.json" {
      nativeBuildInputs = [pkgs.jq];
      src = pornMasterFlux2KleinWorkflow;
    } ''
      jq '
        (.nodes[] | select(.id == 8) | .inputs[0].link) = 720
        | (.nodes[] | select(.id == 8) | .inputs[1].link) = 721
        | (.nodes[] | select(.id == 7) | .inputs[0].link) = 722
        | (.nodes[] | select(.id == 7) | .inputs[1].link) = 723
        | (.nodes[] | select(.id == 13) | .outputs[0].links) = [710]
        | (.nodes[] | select(.id == 13) | .outputs[1].links) = [714]
        | (.nodes[] | select(.id == 179) | .outputs[0].links) = [724]
        | (.nodes[] | select(.id == 201)) |= (
            .order = 26
            | .inputs[0].link = 726
          )
        | .nodes += [
            {
              "id": 256,
              "type": "PrimitiveBoolean",
              "pos": [520, 930],
              "size": [270, 110],
              "flags": {},
              "order": 18,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "BOOLEAN",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "BOOLEAN",
                  "name": "BOOLEAN",
                  "type": "BOOLEAN",
                  "links": [711]
                }
              ],
              "title": "Use Source Width?",
              "properties": {
                "Node name for S&R": "PrimitiveBoolean",
                "cnr_id": "comfy-core"
              },
              "widgets_values": [true]
            },
            {
              "id": 257,
              "type": "PrimitiveInt",
              "pos": [520, 1060],
              "size": [270, 110],
              "flags": {},
              "order": 19,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "INT",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "INT",
                  "name": "INT",
                  "type": "INT",
                  "links": [712]
                }
              ],
              "title": "Custom Width (multiple of 16)",
              "properties": {
                "Node name for S&R": "PrimitiveInt",
                "cnr_id": "comfy-core"
              },
              "widgets_values": [1024, "fixed"]
            },
            {
              "id": 258,
              "type": "ComfySwitchNode",
              "pos": [820, 980],
              "size": [270, 130],
              "flags": {},
              "order": 20,
              "mode": 0,
              "inputs": [
                {"localized_name": "on_false", "name": "on_false", "type": "*", "link": 712},
                {"localized_name": "on_true", "name": "on_true", "type": "*", "link": 710},
                {
                  "localized_name": "switch",
                  "name": "switch",
                  "type": "BOOLEAN",
                  "widget": {"name": "switch"},
                  "link": 711
                }
              ],
              "outputs": [
                {
                  "localized_name": "output",
                  "name": "output",
                  "type": "*",
                  "links": [720, 722]
                }
              ],
              "title": "Width: Custom / Source",
              "properties": {
                "Node name for S&R": "ComfySwitchNode",
                "cnr_id": "comfy-core"
              },
              "widgets_values": [false]
            },
            {
              "id": 259,
              "type": "PrimitiveBoolean",
              "pos": [520, 1220],
              "size": [270, 110],
              "flags": {},
              "order": 21,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "BOOLEAN",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "BOOLEAN",
                  "name": "BOOLEAN",
                  "type": "BOOLEAN",
                  "links": [715]
                }
              ],
              "title": "Use Source Height?",
              "properties": {
                "Node name for S&R": "PrimitiveBoolean",
                "cnr_id": "comfy-core"
              },
              "widgets_values": [true]
            },
            {
              "id": 260,
              "type": "PrimitiveInt",
              "pos": [520, 1350],
              "size": [270, 110],
              "flags": {},
              "order": 22,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "INT",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "INT",
                  "name": "INT",
                  "type": "INT",
                  "links": [716]
                }
              ],
              "title": "Custom Height (multiple of 16)",
              "properties": {
                "Node name for S&R": "PrimitiveInt",
                "cnr_id": "comfy-core"
              },
              "widgets_values": [1024, "fixed"]
            },
            {
              "id": 261,
              "type": "ComfySwitchNode",
              "pos": [820, 1270],
              "size": [270, 130],
              "flags": {},
              "order": 23,
              "mode": 0,
              "inputs": [
                {"localized_name": "on_false", "name": "on_false", "type": "*", "link": 716},
                {"localized_name": "on_true", "name": "on_true", "type": "*", "link": 714},
                {
                  "localized_name": "switch",
                  "name": "switch",
                  "type": "BOOLEAN",
                  "widget": {"name": "switch"},
                  "link": 715
                }
              ],
              "outputs": [
                {
                  "localized_name": "output",
                  "name": "output",
                  "type": "*",
                  "links": [721, 723]
                }
              ],
              "title": "Height: Custom / Source",
              "properties": {
                "Node name for S&R": "ComfySwitchNode",
                "cnr_id": "comfy-core"
              },
              "widgets_values": [false]
            },
            {
              "id": 262,
              "type": "PrimitiveFloat",
              "pos": [1240, 820],
              "size": [300, 110],
              "flags": {},
              "order": 24,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "FLOAT",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "FLOAT",
                  "name": "FLOAT",
                  "type": "FLOAT",
                  "links": [725]
                }
              ],
              "title": "Final Output Scale Multiplier (1.0 = Original)",
              "properties": {
                "Node name for S&R": "PrimitiveFloat",
                "cnr_id": "comfy-core"
              },
              "widgets_values": [1.0]
            },
            {
              "id": 263,
              "type": "ImageScaleBy",
              "pos": [1570, 740],
              "size": [300, 110],
              "flags": {},
              "order": 25,
              "mode": 0,
              "inputs": [
                {"name": "image", "type": "IMAGE", "link": 724},
                {
                  "name": "upscale_method",
                  "type": "COMBO",
                  "widget": {"name": "upscale_method"},
                  "link": null
                },
                {
                  "name": "scale_by",
                  "type": "FLOAT",
                  "widget": {"name": "scale_by"},
                  "link": 725
                }
              ],
              "outputs": [
                {
                  "name": "IMAGE",
                  "type": "IMAGE",
                  "links": [726]
                }
              ],
              "title": "Final Output Resize (After Generation)",
              "properties": {
                "Node name for S&R": "ImageScaleBy",
                "cnr_id": "comfy-core"
              },
              "widgets_values": ["lanczos", 1.0]
            }
          ]
        | .links |= map(
            .[0] as $id
            | select(([689, 690, 691, 692, 699] | index($id)) | not)
          )
        | .links += [
            [710, 13, 0, 258, 1, "INT"],
            [711, 256, 0, 258, 2, "BOOLEAN"],
            [712, 257, 0, 258, 0, "INT"],
            [714, 13, 1, 261, 1, "INT"],
            [715, 259, 0, 261, 2, "BOOLEAN"],
            [716, 260, 0, 261, 0, "INT"],
            [720, 258, 0, 8, 0, "INT"],
            [721, 261, 0, 8, 1, "INT"],
            [722, 258, 0, 7, 0, "INT"],
            [723, 261, 0, 7, 1, "INT"],
            [724, 179, 0, 263, 0, "IMAGE"],
            [725, 262, 0, 263, 2, "FLOAT"],
            [726, 263, 0, 201, 0, "IMAGE"]
          ]
        | .last_node_id = 263
        | .last_link_id = 726
        | .extra.ds = {"scale": 0.68, "offset": [250, 20]}
      ' "$src" > "$out"
    '';

  qwenImage21OmniWorkflow =
    pkgs.runCommand "qwen-image-2.1-omni-v0.2-8step-edit.json" {
      nativeBuildInputs = [pkgs.jq];
      src = pkgs.fetchurl {
        name = "omni-v0.2-8step-i2i.json";
        url = "https://huggingface.co/chatrlabs/Qwen-Image-2.1-Uncensored-Omni-Quantized/resolve/main/omni_v0.2/ComfyUI_workflows/omni-v0.2-8step-i2i.json";
        hash = "sha256-iCVWvJYtiPWBVvc5Iy/oWDp2T2JhmhzNONEjZCPfUeY=";
      };
    } ''
      jq '
        (.nodes[] | select(.id == 1) | .title) = "Input Image 1"
        | (.nodes[] | select(.id == 2) | .title) = "Preserve Input 1 Alpha"
        | (.nodes[] | select(.id == 3)) |= (
            .title = "Qwen3-VL 8B (W4A8)"
            | .widgets_values = ["qwen3vl_8b_w4a8.safetensors", "qwen_image", "default"]
          )
        | (.nodes[] | select(.id == 4) | .title) = "Qwen Image 2.1 VAE"
        | (.nodes[] | select(.id == 5)) |= (
            .title = "Prompt (Qwen Image 2.1)"
            | (.inputs[] | select(.name == "images.image_2") | .link) = 25
            | .widgets_values = [
                "Describe the edit you want here, preserving identity, pose, camera angle, framing, and background unless explicitly changed.",
                "",
                1024
              ]
          )
        | (.nodes[] | select(.id == 6) | .title) = "Get Input 1 Size"
        | (.nodes[] | select(.id == 7)) |= (
            .title = "Auto Width (~1 MP, multiple of 32)"
            | .outputs[1].links = [26]
          )
        | (.nodes[] | select(.id == 8)) |= (
            .title = "Auto Height (~1 MP, multiple of 32)"
            | .outputs[1].links = [30]
          )
        | (.nodes[] | select(.id == 9)) |= (
            .title = "Final Image Size"
            | .pos = [1460, 840]
            | .inputs[0].link = 34
            | .inputs[1].link = 35
          )
        | (.nodes[] | select(.id == 10)) |= (
            .type = "UnetLoaderGGUF"
            | .title = "Qwen Image 2.1 Omni v0.2 (${cfg.qwenImage21Model})"
            | .widgets_values = ["${cfg.qwenImage21Model}"]
            | .properties = {
                "Node name for S&R": "UnetLoaderGGUF",
                "cnr_id": "comfyui-gguf"
              }
          )
        | (.nodes[] | select(.id == 11)) |= (
            .title = "Omni v0.2 Turbo LoRA (8-step / swap to 4-step)"
            | .widgets_values = ["chatrlabs-omni-turbo-v0.2-8step-fp32.safetensors", 1.0]
          )
        | (.nodes[] | select(.id == 12) | .title) = "Qwen 2.1 KV Cache"
        | (.nodes[] | select(.id == 13)) |= (
            .title = "FlowMatch Shift (matches final size)"
            | .inputs[1].link = 36
            | .inputs[2].link = 37
          )
        | (.nodes[] | select(.id == 14)) |= (
            .title = "KSampler (8 steps, CFG 1.0, er_sde)"
            | .widgets_values = [12345, "randomize", 8, 1.0, "er_sde", "simple", 1.0]
          )
        | (.nodes[] | select(.id == 15) | .title) = "VAE Decode"
        | (.nodes[] | select(.id == 16)) |= (
            .title = "Save Output Image (always)"
            | .widgets_values = ["qwen-image-2.1-omni-v0.2/edit"]
          )
        | .nodes += [
            {
              "id": 17,
              "type": "LoadImage",
              "title": "Optional Input Image 2 (Ctrl+M to enable)",
              "pos": [0, 810],
              "size": [340, 320],
              "flags": {},
              "order": 16,
              "mode": 2,
              "inputs": [],
              "outputs": [
                {"name": "IMAGE", "type": "IMAGE", "links": [25], "slot_index": 0},
                {"name": "MASK", "type": "MASK", "links": null, "slot_index": 1}
              ],
              "properties": {"Node name for S&R": "LoadImage"},
              "widgets_values": ["", "image"]
            },
            {
              "id": 18,
              "type": "PrimitiveBoolean",
              "title": "Use Original Aspect (~1 MP) Width?",
              "pos": [420, 1020],
              "size": [270, 110],
              "flags": {},
              "order": 17,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "BOOLEAN",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "BOOLEAN",
                  "name": "BOOLEAN",
                  "type": "BOOLEAN",
                  "links": [27]
                }
              ],
              "properties": {"Node name for S&R": "PrimitiveBoolean", "cnr_id": "comfy-core"},
              "widgets_values": [true]
            },
            {
              "id": 19,
              "type": "PrimitiveInt",
              "title": "Custom Width (multiple of 32)",
              "pos": [420, 1160],
              "size": [270, 110],
              "flags": {},
              "order": 18,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "INT",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "INT",
                  "name": "INT",
                  "type": "INT",
                  "links": [28]
                }
              ],
              "properties": {"Node name for S&R": "PrimitiveInt", "cnr_id": "comfy-core"},
              "widgets_values": [1024, "fixed"]
            },
            {
              "id": 20,
              "type": "ComfySwitchNode",
              "title": "Width: Custom / Auto",
              "pos": [1140, 770],
              "size": [270, 130],
              "flags": {},
              "order": 19,
              "mode": 0,
              "inputs": [
                {"localized_name": "on_false", "name": "on_false", "type": "*", "link": 28},
                {"localized_name": "on_true", "name": "on_true", "type": "*", "link": 26},
                {
                  "localized_name": "switch",
                  "name": "switch",
                  "type": "BOOLEAN",
                  "widget": {"name": "switch"},
                  "link": 27
                }
              ],
              "outputs": [
                {"localized_name": "output", "name": "output", "type": "*", "links": [34, 36]}
              ],
              "properties": {"Node name for S&R": "ComfySwitchNode", "cnr_id": "comfy-core"},
              "widgets_values": [false]
            },
            {
              "id": 21,
              "type": "PrimitiveBoolean",
              "title": "Use Original Aspect (~1 MP) Height?",
              "pos": [420, 1300],
              "size": [270, 110],
              "flags": {},
              "order": 20,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "BOOLEAN",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "BOOLEAN",
                  "name": "BOOLEAN",
                  "type": "BOOLEAN",
                  "links": [31]
                }
              ],
              "properties": {"Node name for S&R": "PrimitiveBoolean", "cnr_id": "comfy-core"},
              "widgets_values": [true]
            },
            {
              "id": 22,
              "type": "PrimitiveInt",
              "title": "Custom Height (multiple of 32)",
              "pos": [420, 1440],
              "size": [270, 110],
              "flags": {},
              "order": 21,
              "mode": 0,
              "inputs": [
                {
                  "localized_name": "value",
                  "name": "value",
                  "type": "INT",
                  "widget": {"name": "value"},
                  "link": null
                }
              ],
              "outputs": [
                {
                  "localized_name": "INT",
                  "name": "INT",
                  "type": "INT",
                  "links": [32]
                }
              ],
              "properties": {"Node name for S&R": "PrimitiveInt", "cnr_id": "comfy-core"},
              "widgets_values": [1024, "fixed"]
            },
            {
              "id": 23,
              "type": "ComfySwitchNode",
              "title": "Height: Custom / Auto",
              "pos": [1140, 1010],
              "size": [270, 130],
              "flags": {},
              "order": 22,
              "mode": 0,
              "inputs": [
                {"localized_name": "on_false", "name": "on_false", "type": "*", "link": 32},
                {"localized_name": "on_true", "name": "on_true", "type": "*", "link": 30},
                {
                  "localized_name": "switch",
                  "name": "switch",
                  "type": "BOOLEAN",
                  "widget": {"name": "switch"},
                  "link": 31
                }
              ],
              "outputs": [
                {"localized_name": "output", "name": "output", "type": "*", "links": [35, 37]}
              ],
              "properties": {"Node name for S&R": "ComfySwitchNode", "cnr_id": "comfy-core"},
              "widgets_values": [false]
            }
          ]
        | .links |= map(
            .[0] as $id
            | select(([11, 12, 16, 17] | index($id)) | not)
          )
        | .links += [
            [25, 17, 0, 5, 2, "IMAGE"],
            [26, 7, 1, 20, 1, "INT"],
            [27, 18, 0, 20, 2, "BOOLEAN"],
            [28, 19, 0, 20, 0, "INT"],
            [30, 8, 1, 23, 1, "INT"],
            [31, 21, 0, 23, 2, "BOOLEAN"],
            [32, 22, 0, 23, 0, "INT"],
            [34, 20, 0, 9, 0, "INT"],
            [35, 23, 0, 9, 1, "INT"],
            [36, 20, 0, 13, 1, "INT"],
            [37, 23, 0, 13, 2, "INT"]
          ]
        | .last_node_id = 23
        | .last_link_id = 37
        | .extra.ds = {"scale": 0.6, "offset": [120, 420]}
      ' "$src" > "$out"
    '';

  nixifiedComfyuiPkgs = import pkgs.path {
    inherit system;
    config = {
      allowUnfree = true;
      cudaSupport = true;
    };
    overlays = patchedNixifiedAiOverlays;
  };

  nixifiedComfyuiPackages = nixifiedComfyuiPkgs.comfyuiPackages;

  patchedComfyuiGguf = nixifiedComfyuiPackages.comfyui-gguf.overrideAttrs (old: {
    postPatch =
      (old.postPatch or "")
      + ''
        substituteInPlace loader.py \
          --replace-fail '"qwen_image"}' '"qwen_image", "qwen_image21"}'
      '';
  });

  comfyuiPackage = nixifiedComfyuiPackages.comfyui;
in {
  imports = [
    {
      disabledModules = ["services/misc/comfyui.nix"];
    }
    nixifiedAiComfyuiModule
  ];

  options.myModules.nixified-ai = {
    enable = lib.mkEnableOption "ComfyUI via nixified-ai";

    modelsDir = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Optional out-of-store directory for ComfyUI model weights (for example,
        a ZFS dataset like /srv/comfyui-models). When set, weights live outside
        /nix/store and are synced by comfyui-models-sync.service.
      '';
    };

    qwenImage21Model = lib.mkOption {
      type = lib.types.enum (builtins.attrNames qwenImage21OmniVariants);
      default = "qwen-image-2.1-omni-v0.2-Q8_0.gguf";
      description = "GGUF filename to use in the Qwen-Image-2.1 Omni v0.2 workflow.";
    };

    lowVram = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Enable conservative memory flags (--cache-none, --disable-smart-memory) for 8 GB GPUs.";
    };

    reserveVramGb = lib.mkOption {
      type = lib.types.str;
      default = "1.5";
      description = "VRAM (GiB) reserved for desktop/other GPU processes (--reserve-vram).";
    };
  };

  config = lib.mkIf cfg.enable {
    nixpkgs.overlays = patchedNixifiedAiOverlays;

    services.comfyui = {
      enable = true;
      package = comfyuiPackage;
      host = "0.0.0.0";
      acceleration = "cuda";
      environmentVariables = {
        PYTORCH_CUDA_ALLOC_CONF = "expandable_segments:True";
      };
      extraFlags =
        [
          "--output-directory"
          comfyuiOutputDirectory
          "--reserve-vram"
          cfg.reserveVramGb
        ]
        ++ lib.optionals cfg.lowVram [
          "--fp8_e4m3fn-text-enc"
          "--cache-none"
          "--disable-smart-memory"
        ]
        ++ lib.optionals (cfg.modelsDir != null) [
          "--extra-model-paths-config"
          "${extraModelPathsYaml}"
        ];
      models = lib.optionals (cfg.modelsDir == null) storeModels;
      customNodes = [
        patchedComfyuiGguf
      ];
    };

    systemd.tmpfiles.rules =
      [
        "d ${comfyuiOutputDirectory} 2775 root users -"
      ]
      ++ lib.optionals (cfg.modelsDir != null) [
        "d ${cfg.modelsDir} 0755 root users -"
      ];

    systemd.services.comfyui-models-sync = lib.mkIf (cfg.modelsDir != null) {
      description = "Sync declared ComfyUI models into ${cfg.modelsDir}";
      wantedBy = ["multi-user.target"];
      after = ["network-online.target"];
      wants = ["network-online.target"];
      unitConfig.RequiresMountsFor = [cfg.modelsDir];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = syncModelsScript;
        TimeoutStartSec = "infinity";
      };
    };

    systemd.services.comfyui = {
      unitConfig.RequiresMountsFor =
        [comfyuiOutputDirectory]
        ++ lib.optionals (cfg.modelsDir != null) [cfg.modelsDir];
      serviceConfig = {
        # No authentication; only accept connections over Tailscale.
        RestrictNetworkInterfaces = "lo tailscale0";
        ExecStartPre = [
          "+${pkgs.writeShellScript "install-comfyui-workflows" ''
            rm -f /var/lib/comfyui/workflows/Qwen-Rapid-AIO-v23-SFW.json
            rm -f /var/lib/comfyui/.local/share/comfyui/user/default/workflows/Qwen-Rapid-AIO-v23-SFW.json
            install -D -o comfyui -g comfyui -m 0644 ${qwenRapidAioWorkflow} /var/lib/comfyui/workflows/Qwen-Rapid-AIO-v23-NSFW.json
            install -D -o comfyui -g comfyui -m 0644 ${qwenRapidAioWorkflow} /var/lib/comfyui/.local/share/comfyui/user/default/workflows/Qwen-Rapid-AIO-v23-NSFW.json
            install -D -o comfyui -g comfyui -m 0644 ${pornMasterFlux2KleinWorkflow} /var/lib/comfyui/workflows/PornMaster-FLUX2-Klein-9B-v4-Turbo-Q4-Image-Edit.json
            install -D -o comfyui -g comfyui -m 0644 ${pornMasterFlux2KleinWorkflow} /var/lib/comfyui/.local/share/comfyui/user/default/workflows/PornMaster-FLUX2-Klein-9B-v4-Turbo-Q4-Image-Edit.json
            install -D -o comfyui -g comfyui -m 0644 ${pornMasterFlux2KleinDimensionsWorkflow} /var/lib/comfyui/workflows/PornMaster-FLUX2-Klein-9B-v4-Turbo-Q4-Copy-or-Custom-Dimensions.json
            install -D -o comfyui -g comfyui -m 0644 ${pornMasterFlux2KleinDimensionsWorkflow} /var/lib/comfyui/.local/share/comfyui/user/default/workflows/PornMaster-FLUX2-Klein-9B-v4-Turbo-Q4-Copy-or-Custom-Dimensions.json
            install -D -o comfyui -g comfyui -m 0644 ${qwenImage21OmniWorkflow} /var/lib/comfyui/workflows/Qwen-Image-2.1-Omni-v0.2-8step-Edit.json
            install -D -o comfyui -g comfyui -m 0644 ${qwenImage21OmniWorkflow} /var/lib/comfyui/.local/share/comfyui/user/default/workflows/Qwen-Image-2.1-Omni-v0.2-8step-Edit.json
            chown -R comfyui:comfyui /var/lib/comfyui/workflows /var/lib/comfyui/.local
          ''}"
        ];
        ReadWritePaths = pkgs.lib.mkAfter [comfyuiOutputDirectory];
        SupplementaryGroups = pkgs.lib.mkAfter ["users"];
        UMask = pkgs.lib.mkForce "0002";
      };
    };
  };
}
