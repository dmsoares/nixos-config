# Edit this configuration file to define what should be installed on
# your system.  Help is available in the configuration.nix(5) man page
# and in the NixOS manual (accessible by running ‘nixos-help’).

{ pkgs, lib, ... }:

{
  imports = [
    # Include the results of the hardware scan.
    ./hardware-configuration.nix
    ../../configuration.nix
  ];

  # Bootloader.
  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;

  # Kernel 6.14+ required for Hawk Point APU (ACP 7.0 DMIC, etc.)
  boot.kernelPackages = pkgs.linuxPackages_latest;

  # NOTE: amd_pmc.enable_stb=1 was here for suspend diagnostics but
  # STB init fails on this machine (ENOMEM), killing the entire amd_pmc
  # driver and making s2idle hang on resume.  Do not re-enable.
  boot.kernelParams = [ ];

  # Blacklist ucsi_acpi to prevent USB-C controller timeout on resume
  boot.blacklistedKernelModules = [ "ucsi_acpi" ];

  # Hibernation resume device (the swap partition).  Required so the kernel
  # knows where to read the saved image back from on boot.  Must be baked
  # into the initrd, so a reboot is needed after changing this.
  boot.resumeDevice = "/dev/disk/by-uuid/009757ef-a4d0-4e64-99da-3fc5cdbff273";

  hardware.tuxedo-drivers.enable = true;
  hardware.tuxedo-control-center.enable = true;

  # Fix broken tccd-sleep.service (upstream bug: quoted ExecStart is treated as path).
  # Empty string first clears the upstream value in the drop-in override.
  systemd.services.tccd-sleep.serviceConfig = {
    ExecStart = lib.mkForce [ "" "${pkgs.systemd}/bin/systemctl stop tccd" ];
    ExecStop = lib.mkForce [ "" "${pkgs.systemd}/bin/systemctl start tccd" ];
  };

  programs.steam.enable = true;

  services.logind.settings.Login = {
    HandleLidSwitch = "suspend-then-hibernate";
    HandleLidSwitchExternalPower = "lock";
    HandleLidSwitchDocked = "ignore";
  };

  # This machine only supports s2idle (no S3/deep), which drains the battery
  # while "suspended" and can die before it ever wakes.  suspend-then-hibernate
  # suspends first, then hibernates to disk before the battery is exhausted:
  #  - low-battery ACPI alarm (_BTP) wakes it to hibernate near low charge, and
  #  - HibernateDelaySec is a hard time cap (whichever comes first).
  # HibernateOnACPower = false keeps it merely suspended while on AC.
  systemd.sleep.settings.Sleep = {
    HibernateDelaySec = "60min";
    HibernateOnACPower = false;
  };

  # Prevent lid-close from waking a suspended laptop on battery.
  # On s2idle (no S3), the EC always wakes on lid state change and there is
  # no LID entry in /proc/acpi/wakeup to disable.  Work around it by
  # re-suspending immediately when the system resumes with the lid closed
  # and no AC power (i.e. inside a bag).
  powerManagement.resumeCommands = ''
    lid=$(cat /proc/acpi/button/lid/LID1/state | ${pkgs.gawk}/bin/awk '{print $2}')
    ac=$(cat /sys/class/power_supply/AC0/online)
    if [ "$lid" = "closed" ] && [ "$ac" = "0" ]; then
      # brief settle time, then re-suspend.  Use suspend-then-hibernate so a
      # spurious lid wake re-arms the hibernate timer instead of dropping to
      # plain suspend (which would drain the battery with no escape hatch).
      sleep 2
      systemctl suspend-then-hibernate
    fi
  '';

  services.atd.enable = true;

  services.openssh.enable = true;

  services.tailscale.enable = true;
  environment.systemPackages = [ pkgs.tailscale ];

  # Firmware (includes AMD ACP/DMIC firmware needed for internal microphone)
  hardware.enableRedistributableFirmware = true;

  # Audio (PipeWire)
  security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    pulse.enable = true;
    jack.enable = true;
  };

  networking.hostName = "tuxedo-laptop"; # Define your hostname.
}
