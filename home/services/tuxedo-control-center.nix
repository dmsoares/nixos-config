{ lib, pkgs, osConfig ? { }, ... }: {
  # The tuxedo-control-center package only exists where the tuxedo-nixos module
  # is imported (tuxedo-laptop), so gate the tray service on the system option.
  systemd.user.services.tuxedo-control-center =
    lib.mkIf (osConfig.hardware.tuxedo-control-center.enable or false) {
      Unit = { Description = "Tuxedo Control Center"; };
      Service = {
        ProtectSystem = "full";
        ProtectHostname = true;
        ProtectKernelTunables = true;
        ProtectControlGroups = true;
        RestrictRealtime = true;
        Group = "users";
        ExecStart = "${lib.getExe pkgs.tuxedo-control-center}";
        Restart = "on-failure";
        RestartSec = 3;
        # Do not restart the service if a --resync is required which is done via a 126 exit code
        RestartPreventExitStatus = 126;
        # Time to wait for the service to stop gracefully before forcefully terminating it
        TimeoutStopSec = 90;
      };
      Install = { WantedBy = [ "default.target" ]; };
    };
}
