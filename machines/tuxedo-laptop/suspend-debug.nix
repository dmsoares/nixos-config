# Suspend-hang diagnostics (added 2026-10-10).  Temporary: remove the import
# from configuration.nix once the hang is diagnosed.
#
# s2idle occasionally hangs on entry or resume (screen off, ~11 W draw, needs
# a hard reset) and the journal loses everything after "PM: suspend entry".
# This module turns those hangs into kernel panics: efi_pstore writes the
# kernel log into EFI variables, systemd-pstore copies it to
# /var/lib/systemd/pstore/<timestamp>/ on the next boot, and the machine
# reboots by itself.  efi_pstore is known to work on this machine -- it
# captured three panics in April 2026.
#
# Cost: a task stuck in D state for 120 s now reboots the machine instead of
# merely logging a warning.
#
# pm_trace was rejected: it stores its hash in the RTC clock, corrupting the
# RTC alarm that suspend-then-hibernate relies on to wake and hibernate.
{ pkgs, ... }: {
  boot.kernel.sysctl = {
    "kernel.softlockup_panic" = 1;
    "kernel.hardlockup_panic" = 1;
    "kernel.hung_task_panic" = 1;
    "kernel.panic" = 10; # seconds until automatic reboot after a panic
  };

  # TLP disables the NMI watchdog by default to save power, which silently
  # disables the hard-lockup detector -- and with it hardlockup_panic above.
  services.tlp.settings.NMI_WATCHDOG = 1;

  # pm_debug_messages: log every PM phase (freeze, suspend, noirq, s2idle
  # loop, resume).  pm_print_times: per-device callback timings, so a slow
  # driver stands out.  Set via sysfs rather than kernel parameters so they
  # take effect on switch, without a reboot.
  systemd.tmpfiles.rules = [
    "w /sys/power/pm_debug_messages - - - - 1"
    "w /sys/power/pm_print_times - - - - 1"
  ];

  # `sudo amd-s2idle test` runs one supervised s2idle cycle and writes a
  # report (hardware-sleep residency, wake sources, firmware problems).
  environment.systemPackages = [ pkgs.amd-debug-tools ];
}
