# On-demand: euclid integration

**Status 11/12/2026: design only. Nothing below is set up yet.** Protocol: [SPEC.md](SPEC.md).

## 1. Decision

The shared root is `/fastdata/on_demand` on euclid, on NVMe, not on the RAID volumes.

```text
Science Portal VM ----+                      +---- archimedes  (MATLAB workers)
                      |  NFS, read/write     |
                      +--> euclid:/fastdata/on_demand <--+
                                             |
                                             +---- wrx80       (MATLAB workers)

Input images: euclid /bigdata* (RAID), read-only on the worker hosts.
```

Why this is suitable:
- The traffic is many small files (triggers, status, polling), which NVMe handles well.
- A job can be submitted again, so losing the folder does not lose source data.

Conditions:
- **`/fastdata` is on a single drive, not mirrored.** Treat results there as temporary. The portal copies
  anything it must keep to its own storage.
- **The same drive holds ClickHouse (`nvme_root`) and PostgreSQL on euclid.** A full `/fastdata` would stop
  them too. Set a retention time (section 4) and watch the free space.
- **Do not copy input images into the work folder.** Refer to them where they are on `/bigdata*`.

## 2. Sharing

- Export `/fastdata/on_demand` over NFS, read/write, to the portal VM and each worker host only. The export
  file is `servers/euclid/etc/exports` in the `astro-infra` repository.
- **Mount it at the same path, `/fastdata/on_demand`, on every host.** Requests contain absolute paths.
- **Use one account for all writes:** create an `ondemand` user and group on euclid and export with
  `all_squash,anonuid=<uid>,anongid=<gid>`. The portal creates a work folder and a worker on another host
  writes into it; without this, user IDs and umasks have to match on all hosts.
- A worker that runs on euclid itself does not go through NFS, so it must run as `ondemand`.
- Mount options on the clients: `hard,_netdev,nofail,lookupcache=positive` (so that a new `.out.json` is
  seen without delay).
- Keep the clocks synchronised (NTP). Claim timeouts compare file times.
- Mount `/bigdata*` project folders read-only on the worker hosts, also at the same paths. Check what each
  host already mounts: it may only have part of the data.
- euclid reboots make the share unavailable.

## 3. Settings

On each worker host, in `/etc/ultrasat/matlab.env` (see `+common/deploy`):

```bash
ON_DEMAND_PATH=/fastdata/on_demand
```

On the portal, the same variable for `python_client`.

Folder layout, per type (`forced_photometry`, `custom_coadd`):

```text
/fastdata/on_demand/<type>/
    inbox/  processed/  work/yyyy/mm/dd/<request_id>/
    workers/<host>.watchdog  workers/<host>.json
    worker_config.json
```

`worker_config.json` is shared by all hosts that serve the type. **Leave `worker_id` empty** in it.

## 4. Retention

`work_retention_days` is empty by default, which keeps work folders forever. Set it in each
`worker_config.json`, for example 14, and tell the portal developer the value.

## 5. One type on several hosts

- Each host writes its own `<type>/workers/<host>.watchdog` and `<host>.json`. Run one worker per type per host.
- A claim is reclaimed only after the larger of `claim_timeout_sec` and the `timeout_sec` of the trigger,
  counted from the claim. Send a `timeout_sec` that covers the longest run.
- Not tested yet with two hosts on NFS: submit many dry-run jobs and check that each runs once.

## 6. Where the workers run

Start on **archimedes and wrx80**. Workers are per type, so placement can change without changing the protocol
or the portal:

| Kind of operation | Where |
|-------------------|-------|
| Reads many FITS files, little CPU | euclid, next to the data |
| CPU heavy, few files | archimedes, wrx80 |

Decide from measurements: have each job report its read time and compute time separately. If one operation has
both light and heavy cases, make them two types, each with its own inbox.

A worker on euclid shares CPU, memory and disk with the databases, so limit it (`MEMORY_MAX`) and check that
MATLAB is licensed there.

## 7. Security

The portal VM is in the DMZ and gets write access to this share. The workers refuse a trigger that points
outside `<type>/work` of its inbox. Real science handlers must also:
- write outputs only inside the work folder;
- accept input files only from the allowed data folders.

## 8. Setup checklist

- [ ] euclid: `ondemand` user and group; `/fastdata/on_demand` owned by it
- [ ] euclid: NFS export entries (through `astro-infra`), reload exports
- [ ] portal VM, archimedes, wrx80: mount at `/fastdata/on_demand`
- [ ] worker hosts: read-only data mounts
- [ ] `worker_config.json` with `work_retention_days`
- [ ] AstroPack deployment copy and units on each worker host (`+common/deploy`)
- [ ] Health check and one `dry_run` job from the portal VM
- [ ] Free space alert on euclid for the drive that holds `/fastdata`
