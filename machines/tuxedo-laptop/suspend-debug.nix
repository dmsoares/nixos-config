# Suspend-hang diagnostics (added 2026-10-10).  Temporary: remove the import
# from configuration.nix once the hang is diagnosed.
#
# s2idle occasionally hangs on entry or resume (screen off, ~11 W draw, needs
# a hard reset).  This module makes the journal show how far a hang got.
#
# The lockup/hung-task panic sysctls that used to live here were removed on
# 2026-10-22.  The observed hang is a device suspend callback (amdgpu, nvme
# pci_pm_suspend) that never returns, which only CONFIG_DPM_WATCHDOG can catch
# -- and it is not set in the nixpkgs kernel.  The panics could therefore never
# capture this hang, only reboot the machine on unrelated stalls.  With them
# went TLP NMI_WATCHDOG=1, which existed only to back hardlockup_panic.
#
# pm_trace was rejected: it stores its hash in the RTC clock, corrupting the
# RTC alarm that suspend-then-hibernate relies on to wake and hibernate.
{ pkgs, ... }: {
  # pm_debug_messages: log every PM phase (freeze, suspend, noirq, s2idle
  # loop, resume).  pm_print_times: per-device callback timings, so a slow
  # driver stands out -- this is what showed amdgpu and nvme never returning
  # on Oct 22.  Set via sysfs rather than kernel parameters so they take
  # effect on switch, without a reboot.
  systemd.tmpfiles.rules = [
    "w /sys/power/pm_debug_messages - - - - 1"
    "w /sys/power/pm_print_times - - - - 1"
  ];

  # `sudo amd-s2idle test` runs one supervised s2idle cycle and writes a
  # report (hardware-sleep residency, wake sources, firmware problems).
  environment.systemPackages = [ pkgs.amd-debug-tools ];
}
