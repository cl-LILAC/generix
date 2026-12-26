"""One local, read-only RNS snapshot. Only allowlisted fields cross into Lisp."""
import contextlib
import json
import os
from pathlib import Path
import sys
import tempfile


def config_root():
    if explicit := os.getenv("GENERIX_SIGNAL_CONFIG"):
        return Path(explicit)
    for root in (Path("/etc/reticulum"), Path.home() / ".config/reticulum"):
        if (root / "config").is_file():
            return root
    return Path.home() / ".reticulum"


def select(record, fields):
    result = {}
    for key in fields.split():
        value = record.get(key)
        if isinstance(value, bytes):
            value = value.hex()
        if isinstance(value, (int, float, str)):
            result[key] = value
    return result


def snapshot():
    import RNS
    from RNS.vendor.configobj import ConfigObj

    root = config_root()
    if not (root / "config").is_file():
        return {"error": "config"}
    options = ConfigObj(str(root / "config"), interpolation=False)["reticulum"]
    if "share_instance" in options and not options.as_bool("share_instance"):
        return {"error": "sharing"}

    # Never load the station's interfaces, including on a failed connection.
    # RNS 1.6 can fall back to standalone mode if both local sockets fail.
    with tempfile.TemporaryDirectory() as temp:
        client = ConfigObj()
        client.filename = str(Path(temp) / "config")
        client["reticulum"] = {"share_instance": "Yes", "enable_transport": "No"}
        for key in ("instance_name", "shared_instance_type", "shared_instance_port",
                    "instance_control_port"):
            if key in options:
                client["reticulum"][key] = options[key]
        client["interfaces"] = {}
        client.write()
        errors = []
        try:
            station = RNS.Reticulum(configdir=temp, require_shared_instance=True,
                                     loglevel=RNS.LOG_ERROR, logdest=errors.append)
        except SystemError:
            return {"error": "offline"}
        if not station.is_connected_to_shared_instance:
            return {"error": "offline"}

        # Match rnstatus authentication without putting the key in the
        # temporary config, command line, logs or response.
        if "rpc_key" in options:
            station.rpc_key = bytes.fromhex(options["rpc_key"])
        else:
            identity = RNS.Identity.from_file(str(root / "storage/transport_identity"))
            if not identity:
                return {"error": "access"}
            station.rpc_key = RNS.Identity.full_hash(identity.get_private_key())

        errors.clear()
        stats = station.get_interface_stats()
        if not stats or errors:
            return {"error": "access"}
        paths = station.get_path_table()
        # A failed path RPC can also return []. Do not report it as an empty table.
        if errors or paths is None:
            return {"error": "paths"}
        fields = ("name short_name hash type status rxb txb bitrate "
                  "frequency bandwidth txpower sf cr rssi snr "
                  "noise_floor interference airtime_short channel_load_short "
                  "signal_quality cpu_temp battery_percent")
        return {
            # The diagnostic client itself creates a local socket. Counting
            # it would change the result just by looking at the station.
            "interfaces": [select(i, fields) for i in stats["interfaces"]
                           if i.get("type") not in ("LocalClientInterface", "LocalServerInterface")],
            "paths": [select(p, "hash hops interface interface_hash via timestamp expires")
                      for p in paths],
        }


if __name__ == "__main__":
    try:
        with contextlib.redirect_stdout(sys.stderr):
            result = snapshot()
        print(json.dumps(result, allow_nan=False))
    except ImportError:
        print('{"error":"missing"}')
    except (Exception, SystemExit):
        print('{"error":"invalid"}')
