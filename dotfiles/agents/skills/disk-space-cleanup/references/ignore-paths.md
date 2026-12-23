# Disk scan exclusions

Keep these machine-specific mountpoints out of root and home scans. Prefer
one-filesystem scans as the primary guardrail.

- `/Volumes/Extreme SSD`
- `/private/var/lib/gitea-runner-external`
- `/mnt/hard-drive` on `railbird-sf`
- `/shared` on `ryzen-shine`
- `/home/imalison/google-drive` (rclone) on `jay-lenovo`
- `/home/imalison/google-drive` on `ryzen-shine` (rclone FUSE mount)
