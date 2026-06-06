# Debugging suspend hangs (Tuxedo InfinityBook Pro Gen10)

This machine only supports s2idle (no S3/deep sleep). Suspend hangs have been observed where the system fails to wake and requires a hard power-off.

## Resolution: suspend-then-hibernate (2026-06)

The "won't wake after a long suspend" and "battery drains fast while suspended"
problems share one root cause: s2idle (no S3) keeps sipping power, and when the
battery dies the machine looks like it "won't wake" (it had powered off) and a
long s2idle also hits an amdgpu resume bug. Fix: hibernate to disk *before* the
battery is exhausted, via `suspend-then-hibernate`. Config in
`machines/tuxedo-laptop/configuration.nix`:

- `boot.resumeDevice` → the swap partition (137 GB > 124 GB RAM, so the image
  fits). **Required to resume from hibernate; only takes effect after a reboot**
  because it is baked into the initrd.
- `services.logind.settings.Login.HandleLidSwitch = "suspend-then-hibernate"`.
- `systemd.sleep.extraConfig`: `HibernateDelaySec=60min` (hard time cap) +
  `HibernateOnACPower=no` (stay merely suspended while on AC; only count down on
  battery). The low-battery ACPI `_BTP` alarm hibernates earlier if it fires;
  the time cap is the proven safety net.
- `powerManagement.resumeCommands` re-suspend hack updated to call
  `systemctl suspend-then-hibernate` (not plain `suspend`) so a spurious lid
  wake re-arms the hibernate timer.

Verified working: `systemctl hibernate` resumes the session; lid-close on
battery hibernates at the cap and resumes cleanly with no re-suspend loop.
RTC wake from s2idle works (`rtcwake -m mem -s 30` self-wakes), which is what
the timer relies on.

### Testing changes to the delay
`HibernateDelaySec` lives in `sleep.conf`, so a plain `nixos-rebuild switch`
applies it (no reboot). **Verify the value actually changed** before testing —
`grep Hibernate /etc/systemd/sleep.conf` — and remember the countdown only runs
on battery (`HibernateOnACPower=no`), so unplug AC and wait past the full delay.

## After a hang and hard reboot

### 1. Read the AMD Smart Trace Buffer

The `amd_pmc.enable_stb=1` kernel parameter is enabled. After a hang+reboot, the STB from the failed suspend is available:

```bash
sudo cat /sys/kernel/debug/amd_pmc/stb_read > /tmp/stb_dump.txt
```

Save this before suspending again — it gets overwritten on the next suspend cycle.

### 2. Check suspend/resume logs from the previous boot

```bash
# Full suspend/resume timeline
journalctl -b -1 --no-pager | grep -iE "suspend|resume|sleep|wake|PM:"

# ACPI errors
journalctl -b -1 --no-pager -k | grep -iE "ACPI.*error|ucsi|amd_pmc"

# tccd-sleep service (should no longer fail after the fix)
journalctl -b -1 --no-pager -u tccd-sleep
```

### 3. Check s0ix residency

If the system wakes but battery drained heavily, s0ix may not be reached:

```bash
sudo cat /sys/kernel/debug/amd_pmc/s0ix_stats
```

A `Success` count of 0 with a non-zero `Attempt` count means the SoC never entered deep idle.

## Next steps if hangs persist

Try these in order, rebuilding and testing after each:

1. **`acpi_osi` parameter** — prevents the BIOS from using broken Windows 11 sleep paths:
   ```nix
   # in machines/tuxedo-laptop/configuration.nix, append to boot.kernelParams:
   boot.kernelParams = [ "amd_pmc.enable_stb=1" ''acpi_osi="!Windows 2022"'' ];
   ```
   Caveat: may affect fan control or brightness. Revert if new issues appear.

2. **BIOS update** — the ACPI errors (`_SB.PEP._DSM`, `NPCF`) are firmware bugs. Check your Tuxedo customer account at https://www.tuxedocomputers.com/en/Downloads-Drivers.tuxedo for newer BIOS/EC firmware.

3. **Kernel version** — if the issue started with a specific kernel, pin to an older one temporarily:
   ```nix
   boot.kernelPackages = pkgs.linuxPackages_6_12;  # or another known-good version
   ```

## Current mitigations applied

All in `machines/tuxedo-laptop/configuration.nix`:

- `boot.blacklistedKernelModules = [ "ucsi_acpi" ]` — prevents USB-C controller timeout on resume
- `boot.kernelParams = [ "amd_pmc.enable_stb=1" ]` — enables suspend diagnostics
- `systemd.services.tccd-sleep.serviceConfig` override — fixes broken TCC sleep/resume service
