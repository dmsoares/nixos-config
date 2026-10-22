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
    # Temporary: PM-phase logging for the s2idle hangs.  Remove when done.
    ./suspend-debug.nix
  ];

  # Bootloader.
  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;
  # The ESP is 511 MB and each distinct kernel+initrd pair is ~41 MB, so
  # without a cap enough kernel bumps between GCs would fill it.
  boot.loader.systemd-boot.configurationLimit = 10;

  # Strix Point (Ryzen AI 9 HX 370).  Track the newest kernel: the in-tree
  # YT6801 Ethernet driver (dwmac-motorcomm) needs 7.0+ and is absent from 6.18
  # LTS; the Strix Point s2idle ISM deadlock fix needs 7.1.6+; the YT6801
  # suspend-freeze fix (stmmac "mask interrupts when stopping DMA in suspend")
  # is in 7.2.x.  TUXEDO's minimum (keyboard after standby) is 6.17.
  boot.kernelPackages = pkgs.linuxPackages_latest;

  # NOTE: amd_pmc.enable_stb=1 was here for suspend diagnostics but
  # STB init fails on this machine (ENOMEM), killing the entire amd_pmc
  # driver and making s2idle hang on resume.  Do not re-enable.
  #
  # amdgpu.dcdebugmask=0x610 disables PSR (0x10), PSR-SU (0x200) and Panel
  # Replay (0x400).  This is TUXEDO's own fix for this exact board: TUXEDO OS's
  # Tomte installs tuxedo-board-xxkk4nax-xxsp4nax (DMI board_name), whose only
  # dependency is tuxedo-fix-amdgpu-disable-psr-replay -- and no other board
  # gets it.  Added 2026-10-22 as a single-variable experiment against the
  # s2idle hangs (amdgpu pci_pm_suspend never returning, ~5% of cycles); every
  # resume also logs `handle_hpd_irq_replay_sink DPCD read 0x378 failed`.
  # Power cost should be nil: measured in Sep 2026, the panel never actually
  # entered PSR or Replay on this machine.
  #
  # acpi.ec_no_wakeup=1 stops EC events (lid close, AC plug/unplug, keyboard)
  # from waking s2idle; before, those woke it through the ACPI SCI (IRQ 9).
  # Lid OPEN still wakes it: the EC pulses the power-button line (GPIO 0,
  # IRQ 7 via pinctrl_amd), the same path as the power button -- verified
  # 2026-10-22, every wake logged "GPIO 0 is active".  TUXEDO ships this as
  # tuxedo-fix-no-ec-wakeup.  It replaces a resume hook that re-suspended when
  # the lid was closed on battery: that hook ran ~95 times Aug-Oct 2026 and
  # never once fired, and in the Oct 21 in-bag incident the EC wake itself hung
  # before the hook could run.  Every avoided wake is one fewer s2idle cycle.
  boot.kernelParams = [
    "amdgpu.dcdebugmask=0x610"
    "acpi.ec_no_wakeup=1"
  ];

  # ucsi_acpi times out talking to the USB-C controller on every resume:
  #   ucsi_acpi USBC000:00: failed to re-enable notifications (-110)
  # 29 times in Mar 2026 (plus GET_CONNECTOR_STATUS failed (-110)), and again
  # on 3/3 resumes when the blacklist was lifted on 2026-10-22 (kernel 7.2.8).
  # Cost of the blacklist: no USB-C role/PD info in /sys/class/typec.
  # Search older boots with `journalctl _TRANSPORT=kernel -g ucsi` -- `-k`
  # silently limits the search to the current boot.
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
  # customPowerActionSuspend in home/hyprland/programs/dank-material-shell/
  # settings.json).
  #
  # Screen lock on sleep is also a DMS setting in that file:
  # lockBeforeSuspend = true makes DMS hold a logind delay inhibitor and lock
  # the session on PrepareForSleep, covering every sleep path (lid, alias,
  # menu, idle, hibernate).  Check with `systemd-inhibit --list` ("Lock before
  # suspend").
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

  services.atd.enable = true;

  # SSH is reachable over Tailscale only.  Password login stays on: the only
  # login since Jul 2026 was keyboard-interactive from a tailnet address, and
  # there is no authorized_keys.  Before this, port 22 with password auth was
  # open on whatever Wi-Fi the laptop joined.
  services.openssh = {
    enable = true;
    openFirewall = false;
  };
  networking.firewall.interfaces.tailscale0.allowedTCPPorts = [ 22 ];

  services.tailscale.enable = true;

  # Firmware updates over LVFS (NVMe, UEFI dbx, USB4 retimers).  The BIOS
  # itself comes from TUXEDO's EFI updater (N.1.22A24, installed Oct 2026).
  services.fwupd.enable = true;

  # Start dockerd on first use (socket activation) instead of at boot.  No
  # container is meant to run unattended here: in Sep 2026 two long-running
  # structurizr containers caused ~30 W bursts every ~60 s on battery.
  virtualisation.docker.enableOnBoot = false;

  # Firmware (linux-firmware: amdgpu, iwlwifi, ACP, microcode).  This did NOT
  # fix the internal mic: as of 2026-10-22 the kernel logs
  # "acp_asoc_acp70.0: No matching ASoC machine driver found" (needs a DMI quirk).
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
