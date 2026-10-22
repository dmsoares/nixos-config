# Edit this configuration file to define what should be installed on
# your system.  Help is available in the configuration.nix(5) man page
# and in the NixOS manual (accessible by running ‘nixos-help’).

{ lib, pkgs, ... }:
# NOTE (2026-09-21): battery charge limiting works, but ONLY via udev.
#
# hardware.tuxedo-drivers.settings.charging-profile emits a udev rule
#   SUBSYSTEM=="platform", DRIVER=="tuxedo_keyboard",
#   ATTR{charging_profile/charging_profile}="balanced"
# which applies at device add and holds.  Values: high_capacity | balanced |
# stationary; "balanced" caps charge near 80%.
#
# Do NOT replace this with a script that writes the sysfs file directly.  A
# shell `echo balanced > .../charging_profile` is accepted and reads back
# correctly, then reverts to high_capacity in under a second -- measured for
# both "balanced" and "stationary".  udev's ATTR= write (no trailing newline,
# applied during the add event) is what actually sticks.  A oneshot unit plus a
# udev rule on AC events was tried first and did not work for this reason.
#
# This pack was already down to 75% of design capacity (60.1 Wh of 80.1 Wh)
# after ~1 year of charging to 100%.
{
  imports = [
    # Include the results of the hardware scan.
    ./hardware-configuration.nix
    ../../configuration.nix
    # Temporary: turns s2idle hangs into captured panics.  Remove when done.
    ./suspend-debug.nix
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

  hardware.tuxedo-drivers = {
    enable = true;
    settings.charging-profile = "balanced";
  };

  # tuxedo-rs (tailord) replaces TUXEDO Control Center for fan curves and
  # keyboard backlight.  It deliberately does NOT manage CPU/EPP or AC-vs-battery
  # switching -- TLP owns all of that below.  Unlike TCC it lives in nixpkgs
  # proper, which is what lets the third-party tuxedo-nixos flake input go away.
  hardware.tuxedo-rs = {
    enable = true;
    tailor-gui.enable = true;
  };

  # ABM (adaptive backlight management) is deliberately left alone.
  #
  # /sys/class/drm/card*-eDP-1/amdgpu/panel_power_savings dims the backlight and
  # compensates in pixel values.  The amdgpu driver auto-selects it by power
  # source: 0 on AC, 1 on battery.  Measured on battery 2026-09-21, median of 12
  # samples per level:
  #   0: 10.86 W   1: 10.09 W (default)   2: 10.08 W   3: 9.32 W   4: 8.80 W
  # Levels 3 and 4 are worth ~0.77 W and ~1.29 W (~30 and ~50 min of runtime) but
  # wash out contrast too much to live with.  Level 2 saves nothing measurable.
  # The driver default was therefore kept.
  #
  # To revisit: a oneshot writing the level, plus a udev rule on AC0 change
  # events (the driver re-applies its own level on every power transition, so a
  # boot-time write alone does not hold).

  # TLP owns CPU/EPP, platform profile, PCIe ASPM, runtime PM and radio power.
  # It is a superset of power-profiles-daemon and, unlike PPD, has settings that
  # reduce power while the CPU is idle -- which is this machine's normal state.
  # Measured gain on this hardware was modest (~0.4 W out of 11.2 W idle); the
  # larger win is that the configuration is declarative here rather than living
  # in mutable /var/lib/tcc state.
  services.tlp = {
    enable = true;
    settings = {
      # amd_pstate runs in "active" mode (amd-pstate-epp).  The governor must
      # stay "powersave" for EPP to have any effect -- "performance" would pin
      # maximum frequency.  CPU_ENERGY_PERF_POLICY is the real lever.
      CPU_DRIVER_OPMODE_ON_AC = "active";
      CPU_DRIVER_OPMODE_ON_BAT = "active";
      CPU_SCALING_GOVERNOR_ON_AC = "powersave";
      CPU_SCALING_GOVERNOR_ON_BAT = "powersave";
      CPU_ENERGY_PERF_POLICY_ON_AC = "balance_performance";
      CPU_ENERGY_PERF_POLICY_ON_BAT = "power";

      # Turbo stays on when unplugged: measurement showed CPU idle power is not
      # the bottleneck, so cutting boost costs responsiveness for little gain.
      # Set CPU_BOOST_ON_BAT = 0 if background bursts turn out to dominate.
      CPU_BOOST_ON_AC = 1;
      CPU_BOOST_ON_BAT = 1;

      PLATFORM_PROFILE_ON_AC = "balanced";
      PLATFORM_PROFILE_ON_BAT = "low-power";

      PCIE_ASPM_ON_AC = "default";
      PCIE_ASPM_ON_BAT = "powersave";

      RUNTIME_PM_ON_AC = "auto";
      RUNTIME_PM_ON_BAT = "auto";

      WIFI_PWR_ON_AC = "off";
      WIFI_PWR_ON_BAT = "on";

      USB_AUTOSUSPEND = 1;
    };
  };

  programs.steam.enable = true;

  services.logind.settings.Login = {
    HandleLidSwitch = "suspend-then-hibernate";
    HandleLidSwitchExternalPower = "lock";
    HandleLidSwitchDocked = "ignore";
  };

  # This machine only supports s2idle (no S3/deep), which drains the battery
  # while "suspended" and can die before it ever wakes.  suspend-then-hibernate
  # suspends first, then hibernates to disk after HibernateDelaySec.
  #
  # That timer is the ONLY safeguard while suspended: UPower is frozen with
  # everything else, and the firmware never arms the low-battery ACPI alarm
  # (/sys/class/power_supply/BAT0/alarm reads 0), so nothing wakes the machine
  # on low charge.  Plain `systemctl suspend` therefore has no escape hatch --
  # route every suspend through suspend-then-hibernate (alias below, DMS's
  # customPowerActionSuspend in ~/.config/DankMaterialShell/settings.json).
  #
  # HibernateOnACPower must stay true.  With false, a suspend on AC wakes every
  # HibernateDelaySec only to suspend again -- ~8 s2idle transitions per night
  # -- and s2idle transitions hang roughly 1 in 20 on this machine (amdgpu/nvme
  # device suspend never returns; Oct 2026).  Hibernate has been reliable.
  # Worst case seen: Oct 21, after a night of that loop the laptop was
  # unplugged and the lid closed (both EC wake events), the transition hung,
  # and it ran at ~11 W in a bag for an hour, booting next at 85 °C.  Hibernated,
  # it would have been off.
  systemd.sleep.settings.Sleep = {
    HibernateDelaySec = "60min";
    HibernateOnACPower = true;
  };

  # Overrides the shared `suspend` alias; mkAfter so this definition wins.
  environment.interactiveShellInit = lib.mkAfter ''
    alias suspend='systemctl suspend-then-hibernate'
  '';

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
