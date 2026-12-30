# Booting Mezzano from a USB stick

The first kboot menu entry uses normal paging. UEFI loads the wired pages,
then Mezzano takes ownership of xHCI and finds its backing store by UUID.
The stick stays in use for the entire session. Unplugging it can lose data
or stop the system.

## Hardware to try

* Use x86-64 UEFI and an expendable stick of at least 8 GB. The image
  replaces the partition table. Keep the original image as a backup.
* Plug the stick, keyboard and mouse directly into xHCI ports before boot.
  For the first test, avoid hubs and docks. Use a keyboard and relative
  three-button mouse that support HID boot protocol. Wheel reports,
  touchpads, hotplug enumeration and hub traversal are outside this driver.
* Storage needs SCSI transparent Bulk-Only Transport on LUN 0, 512-byte
  sectors and READ CAPACITY(10). Write support also requires MODE SENSE(6)
  and SYNCHRONIZE CACHE. A UAS-only drive will not work.
* Select the stick in the UEFI boot menu. The standard configuration
  expects the stick at hd0 and the Lisp image in partition 2. Disconnect
  other copies of the same image so there is only one matching UUID.

## Building and testing

From MBuild, run `make cold-image` and warm the image with the file
server available. Wait for the desktop snapshot to finish and stop the VM
before copying its disk. The packaging tool checks the MBR layout and
UEFI files, then marks the FAT partition as an ESP in a new copy. It
does not change the default boot entry or warm a cold image.

```sh
Mezzano/tools/kboot/make-usb-image mezzano.image usb.img
Mezzano/tools/kboot/test-usb-boot usb.img
Mezzano/tools/kboot/test-usb-boot --usb2 usb.img
```

The test needs QEMU, KVM, the serial REPL boot hook and OVMF. Set
`OVMF_FIRMWARE` to the firmware file if needed. Both tests use a temporary
overlay and run without a network adapter, PS/2 or any other disk. They
check keyboard and mouse input, flush the disk and save an array in a
snapshot, then reset and check the array and input again.

## Checking a physical boot

In the Lisp listener, evaluate these forms.

```lisp
(mezzano.driver.usb.xhci:probe)
(list mezzano.supervisor::*paging-read-only*
      (mezzano.supervisor::disk-flush mezzano.supervisor::*paging-disk*))
```

Look for a disk, increasing keyboard and mouse report counts, and
`(NIL T)` for writable paging with a successful flush. Test a snapshot
with disposable data. Wait for `End snapshot.` on the serial console
before resetting. If startup fails, capture the serial log from PCI
detection through the first failure, including the xHCI port and slot
lines. COM1 defaults to 115200 baud.
