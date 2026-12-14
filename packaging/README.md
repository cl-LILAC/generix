# Hardware Rack permissions

PipeWire (`wpctl` and `pw-dump`), NetworkManager or iwd, BlueZ
(`bluetoothctl`) and `powerprofilesctl` use their existing services and
session policies. They need no Generix udev rules. Check that the service is
running and the user is authorized if a control is unavailable.

## Laptop backlight

Generix first writes `/sys/class/backlight/*/brightness` and can fall back to
`brightnessctl`. The supplied rule tags backlights for `uaccess`.
[systemd's seat rule](https://github.com/systemd/systemd/blob/main/rules.d/73-seat-late.rules.in)
applies ACLs to device nodes. The tag alone leaves the sysfs attribute unchanged.

For **one trusted user on a dedicated machine**, the optional ownership rule
lets that account write brightness directly without a helper or group. This
grant persists across logout and seat changes. On shared machines, keep the
existing session policy instead.

From the repository root, run these commands as the intended desktop user.
The first command installs the rules with the ownership grant disabled.
The second enables it for that user's numeric UID.

```sh
sudo install -Dm644 packaging/90-generix-hardware.rules /etc/udev/rules.d/90-generix-hardware.rules
sudo sed -i "/RUN+=/ { s/^# //; s/GENERIX_UID/$(id -u)/; }" /etc/udev/rules.d/90-generix-hardware.rules
sudo udevadm control --reload-rules && sudo udevadm trigger --action=add --subsystem-match=backlight
sudo udevadm settle
ls -l /sys/class/backlight/*/brightness
```

For external monitor tools, the commented DDC/CI example belongs in
`/etc/udev/rules.d/70-generix-ddc.rules`, before the seat rule. Enable it only
for a verified monitor bus. Raw I²C access reaches every device on that bus.
Reload as above and trigger the `i2c-dev` subsystem. This grants bus access only.

## ACPI power profiles

On a lean host such as lilac-os, use this optional
[tmpfiles configuration](https://man7.org/linux/man-pages/man5/tmpfiles.d.5.html)
only if `/sys/firmware/acpi/platform_profile` exists and no daemon manages it.
The `generix-power` group can change the system-wide profile even outside
an active desktop session. Skip group creation if it already exists.

```sh
sudo groupadd --system generix-power
sudo usermod --append --groups generix-power "$(id -un)"
sudo install -Dm644 packaging/generix-hardware-tmpfiles.conf /etc/tmpfiles.d/generix-hardware.conf
sudo systemd-tmpfiles --create /etc/tmpfiles.d/generix-hardware.conf
```

Sign out and back in for the new group to take effect. To revoke these
optional grants, remove the corresponding local rules and tmpfiles snippets,
remove any group membership you added, and reboot to reset sysfs ownership.
