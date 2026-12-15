{ pkgs }:

let
  unitFile = pkgs.writeText "t3code.service" ''
    [Unit]
    Description=T3 Code server

    [Service]
    Type=simple
    WorkingDirectory=%h
    Environment="PATH=%h/.local/bin:%h/.nix-profile/bin:/usr/local/bin:/usr/bin:/bin"
    Environment="T3CODE_HOME=%h/.t3"
    EnvironmentFile=-%h/.t3/service.env
    ExecStart=%h/.nix-profile/bin/t3 serve --tailscale-serve
    KillMode=mixed
    OOMPolicy=continue
    Restart=always
    RestartSec=5s
    CPUWeight=1000
    IOWeight=1000
    MemoryLow=1536M
    OOMScoreAdjust=100

    [Install]
    WantedBy=default.target
  '';
in
pkgs.writeShellApplication {
  name = "t3-server-setup";
  runtimeInputs = [
    pkgs.coreutils
    pkgs.diffutils
  ];
  text = ''
    unit_dir="''${XDG_CONFIG_HOME:-$HOME/.config}/systemd/user"
    unit_path="$unit_dir/t3code.service"
    mkdir -p "$unit_dir"

    changed=0
    if [[ ! -f "$unit_path" ]] || ! cmp -s "${unitFile}" "$unit_path"; then
      install -m 0644 "${unitFile}" "$unit_path"
      changed=1
    fi

    if ! command -v systemctl >/dev/null 2>&1; then
      echo "t3-server-setup: systemctl not found; wrote $unit_path only" >&2
      exit 0
    fi

    if (( changed )); then
      systemctl --user daemon-reload
    fi

    if ! systemctl --user is-enabled --quiet t3code.service 2>/dev/null; then
      systemctl --user enable t3code.service
    fi

    if ! systemctl --user is-active --quiet t3code.service 2>/dev/null; then
      systemctl --user start t3code.service
    fi

    if command -v loginctl >/dev/null 2>&1; then
      user_name="''${USER:-$(id -un)}"
      linger="$(loginctl show-user "$user_name" -p Linger --value 2>/dev/null || true)"
      if [[ "$linger" == "no" ]]; then
        echo "note: loginctl reports Linger=no for $user_name; enable lingering so t3code.service survives logout:"
        echo "  sudo loginctl enable-linger $user_name"
      fi
    fi
  '';
}
