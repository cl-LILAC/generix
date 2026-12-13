;;;; Pure-Lisp Linux /sys Hardware Device Tree model & CLOS presentations.
;;;; Enumerates PCI, USB, DRM, Block, and Network devices safely without
;;;; external binaries (no lspci/lsusb/lsblk dependency).

(in-package #:generix.process-inspector)

(defclass hw-device ()
  ((subsystem :initarg :subsystem :reader hw-device-subsystem)
   (id :initarg :id :reader hw-device-id)
   (name :initarg :name :reader hw-device-name)
   (driver :initarg :driver :initform nil :reader hw-device-driver)
   (summary :initarg :summary :initform "" :reader hw-device-summary)
   (attributes :initarg :attributes :initform nil :reader hw-device-attributes)))

(define-presentation-type hw-device (presentation-object)
  "A Linux hardware device discovered from sysfs.")

(defmethod present-object ((d hw-device))
  (values 'hw-device (format nil "~A:~A (~A)"
                             (string-downcase (symbol-name (hw-device-subsystem d)))
                             (hw-device-id d)
                             (hw-device-name d))))

(defmethod inspect-object ((d hw-device) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (append
     (list (format nil "~A  [~A]" (hw-device-name d) (hw-device-id d))
           (format nil "Subsystem  ~A   Driver  ~A"
                   (hw-device-subsystem d) (or (hw-device-driver d) "—")))
     (loop for (k . v) in (hw-device-attributes d)
           collect (format nil "~A   ~A" k v)))))

(defun symlink-basename (path)
  (let ((target (read-symlink-safe path)))
    (when (and target (plusp (length target)))
      (let ((slash (position #\/ target :from-end t)))
        (if slash (subseq target (1+ slash)) target)))))

(defun clean-hex (s)
  (let ((t1 (trim-line s)))
    (if (and (>= (length t1) 2) (string-equal t1 "0x" :end1 2))
        (string-downcase (subseq t1 2))
        (string-downcase t1))))

(defun pci-vendor-name (hex)
  (cond ((string= hex "1002") "AMD")
        ((string= hex "1022") "AMD")
        ((string= hex "8086") "Intel")
        ((string= hex "10de") "NVIDIA")
        ((string= hex "10ec") "Realtek")
        ((string= hex "14e4") "Broadcom")
        ((string= hex "17cb") "Qualcomm")
        ((string= hex "144d") "Samsung")
        ((string= hex "15b7") "WD/SanDisk")
        ((string= hex "1987") "Phison")
        ((string= hex "1b21") "ASMedia")
        ((string= hex "1af4") "VirtIO")
        ((string= hex "1b36") "QEMU")
        ((string= hex "1d6a") "Aquantia")
        ((string= hex "2646") "Kingston")
        ((string= hex "c0a9") "Micron/Crucial")
        (t nil)))

(defun pci-class-name (hex)
  (let ((prefix (if (>= (length hex) 4) (subseq hex 0 4) hex))
        (base (if (>= (length hex) 2) (subseq hex 0 2) hex)))
    (cond ((string= prefix "0108") "NVMe")
          ((string= prefix "0106") "SATA")
          ((string= prefix "0200") "Ethernet")
          ((string= prefix "0280") "Wi-Fi")
          ((string= prefix "0300") "VGA/GPU")
          ((string= prefix "0302") "3D GPU")
          ((string= prefix "0403") "HD Audio")
          ((string= prefix "0c03") "USB Host")
          ((string= prefix "0c05") "SMBus")
          ((string= prefix "0600") "Host Bridge")
          ((string= prefix "0604") "PCIe Bridge")
          ((string= prefix "0601") "ISA Bridge")
          ((string= base "01") "Storage")
          ((string= base "02") "Network")
          ((string= base "03") "Display")
          ((string= base "04") "Multimedia")
          ((string= base "06") "Bridge")
          ((string= base "0c") "Serial Bus")
          ((string= base "10") "Crypto")
          (t "PCI Device"))))

(defun scan-pci-devices ()
  (let ((res nil))
    (ignore-errors
      (sb-ext:map-directory
       (lambda (p)
         (let* ((id (file-namestring p))
                (dir (format nil "/sys/bus/pci/devices/~A/" id))
                (vendor (clean-hex (read-first-line (concatenate 'string dir "vendor"))))
                (device (clean-hex (read-first-line (concatenate 'string dir "device"))))
                (cls (clean-hex (read-first-line (concatenate 'string dir "class"))))
                (driver (symlink-basename (concatenate 'string dir "driver")))
                (link-spd (read-first-line (concatenate 'string dir "current_link_speed")))
                (link-w (read-first-line (concatenate 'string dir "current_link_width")))
                (numa (read-first-line (concatenate 'string dir "numa_node")))
                (vname (pci-vendor-name vendor))
                (cname (pci-class-name cls))
                (label (format nil "~A · ~A [~A:~A]" cname (or vname vendor) vendor device)))
           (push (make-instance 'hw-device
                   :subsystem :pci
                   :id id
                   :name label
                   :driver driver
                   :summary (format nil "~A  ~A~@[  (~A)~]" id label driver)
                   :attributes (remove nil
                                       (list (cons "Slot" id)
                                             (cons "Class" (format nil "~A (0x~A)" cname cls))
                                             (cons "Vendor:Device" (format nil "~A:~A~@[ (~A)~]" vendor device vname))
                                             (cons "Driver" (or driver "none"))
                                             (when (and link-spd (plusp (length link-spd)))
                                               (cons "PCIe Link" (format nil "~A x~A" link-spd (or link-w "?"))))
                                             (when (and numa (plusp (length numa)))
                                               (cons "NUMA Node" numa))
                                             (cons "Sysfs" dir))))
                 res)))
       #p"/sys/bus/pci/devices/" :files :as-files :directories :as-files :classify-symlinks nil))
    (sort res #'string< :key #'hw-device-id)))

(defun scan-usb-devices ()
  (let ((res nil))
    (ignore-errors
      (sb-ext:map-directory
       (lambda (p)
         (let ((id (file-namestring p)))
           ;; Skip interface sub-nodes like "1-2:1.0"
           (when (and (plusp (length id)) (not (find #\: id)))
             (let* ((dir (format nil "/sys/bus/usb/devices/~A/" id))
                    (vid (read-first-line (concatenate 'string dir "idVendor")))
                    (pid (read-first-line (concatenate 'string dir "idProduct")))
                    (mfg (read-first-line (concatenate 'string dir "manufacturer")))
                    (prod (read-first-line (concatenate 'string dir "product")))
                    (spd (read-first-line (concatenate 'string dir "speed")))
                    (driver (symlink-basename (concatenate 'string dir "driver"))))
               (when (or vid prod)
                 (let ((label (cond ((and mfg prod (plusp (length mfg)) (plusp (length prod)))
                                     (format nil "~A ~A" mfg prod))
                                    ((and prod (plusp (length prod))) prod)
                                    (t (format nil "USB ~A:~A" (or vid "?") (or pid "?"))))))
                   (push (make-instance 'hw-device
                           :subsystem :usb
                           :id id
                           :name label
                           :driver driver
                           :summary (format nil "~A  ~A~@[  (~A Mbps)~]" id label (and spd (plusp (length spd)) spd))
                           :attributes (remove nil
                                               (list (cons "Bus-Port" id)
                                                     (when (and vid pid) (cons "ID" (format nil "~A:~A" vid pid)))
                                                     (when (and mfg (plusp (length mfg))) (cons "Manufacturer" mfg))
                                                     (when (and prod (plusp (length prod))) (cons "Product" prod))
                                                     (when (and spd (plusp (length spd))) (cons "Speed" (format nil "~A Mbps" spd)))
                                                     (cons "Driver" (or driver "usb"))
                                                     (cons "Sysfs" dir))))
                         res)))))))
       #p"/sys/bus/usb/devices/" :files :as-files :directories :as-files :classify-symlinks nil))
    (sort res #'string< :key #'hw-device-id)))

(defun scan-drm-devices ()
  (let ((res nil))
    (ignore-errors
      (sb-ext:map-directory
       (lambda (p)
         (let ((id (file-namestring p)))
           (when (and (>= (length id) 5) (string= id "card" :end1 4))
             (let* ((dir (format nil "/sys/class/drm/~A/" id))
                    (status (read-first-line (concatenate 'string dir "status")))
                    (enabled (read-first-line (concatenate 'string dir "enabled")))
                    (driver (symlink-basename (concatenate 'string dir "device/driver")))
                    (modes (read-first-line (concatenate 'string dir "modes")))
                    (vram-tot (read-int-file (concatenate 'string dir "device/mem_info_vram_total")))
                    (is-conn (find #\- id))
                    (label (if is-conn
                               (format nil "~A [~A]" id (or status "unknown"))
                               (format nil "GPU ~A (~A)" id (or driver "drm")))))
               (push (make-instance 'hw-device
                       :subsystem :drm
                       :id id
                       :name label
                       :driver driver
                       :summary (if is-conn
                                    (format nil "~A  ~A~@[  ~A~]" id (or status "—") (and modes (plusp (length modes)) modes))
                                    (format nil "~A  driver:~A~@[  VRAM:~A~]" id (or driver "—")
                                            (and vram-tot (format-bytes-short vram-tot))))
                       :attributes (remove nil
                                           (list (cons "DRM Node" id)
                                                 (when status (cons "Status" status))
                                                 (when enabled (cons "Enabled" enabled))
                                                 (when (and modes (plusp (length modes))) (cons "Preferred Mode" modes))
                                                 (when vram-tot (cons "VRAM Total" (format-bytes-short vram-tot)))
                                                 (cons "Driver" (or driver "—"))
                                                 (cons "Sysfs" dir))))
                     res)))))
       #p"/sys/class/drm/" :files :as-files :directories :as-files :classify-symlinks nil))
    (sort res #'string< :key #'hw-device-id)))

(defun scan-block-devices ()
  (let ((res nil))
    (ignore-errors
      (sb-ext:map-directory
       (lambda (p)
         (let ((id (file-namestring p)))
           (unless (or (and (>= (length id) 4) (string= id "loop" :end1 4))
                       (and (>= (length id) 3) (string= id "ram" :end1 3)))
             (let* ((dir (format nil "/sys/block/~A/" id))
                    (sectors (or (read-int-file (concatenate 'string dir "size")) 0))
                    (bytes (* sectors 512))
                    (model (read-first-line (concatenate 'string dir "device/model")))
                    (rot (read-int-file (concatenate 'string dir "queue/rotational")))
                    (sched (read-first-line (concatenate 'string dir "queue/scheduler")))
                    (driver (symlink-basename (concatenate 'string dir "device/driver")))
                    (media (cond ((eql rot 0) "SSD/NVMe") ((eql rot 1) "HDD") (t "Block")))
                    (label (format nil "~A · ~A (~A)" id (if (and model (plusp (length model))) model media)
                                   (format-bytes-short bytes))))
               (push (make-instance 'hw-device
                       :subsystem :block
                       :id id
                       :name label
                       :driver driver
                       :summary (format nil "~A  ~A  ~A" id (format-bytes-short bytes)
                                        (if (and model (plusp (length model))) model media))
                       :attributes (remove nil
                                           (list (cons "Device" (format nil "/dev/~A" id))
                                                 (cons "Size" (format nil "~A (~:D sectors)" (format-bytes-short bytes) sectors))
                                                 (cons "Media" media)
                                                 (when (and model (plusp (length model))) (cons "Model" model))
                                                 (when (and sched (plusp (length sched))) (cons "Scheduler" sched))
                                                 (cons "Driver" (or driver "—"))
                                                 (cons "Sysfs" dir))))
                     res)))))
       #p"/sys/block/" :files :as-files :directories :as-files :classify-symlinks nil))
    (sort res #'string< :key #'hw-device-id)))

(defun scan-net-devices ()
  (let ((res nil))
    (ignore-errors
      (sb-ext:map-directory
       (lambda (p)
         (let* ((id (file-namestring p))
                (dir (format nil "/sys/class/net/~A/" id))
                (state (or (read-first-line (concatenate 'string dir "operstate")) "unknown"))
                (mac (read-first-line (concatenate 'string dir "address")))
                (mtu (read-int-file (concatenate 'string dir "mtu")))
                (spd (read-int-file (concatenate 'string dir "speed")))
                (rx (read-int-file (concatenate 'string dir "statistics/rx_bytes")))
                (tx (read-int-file (concatenate 'string dir "statistics/tx_bytes")))
                (driver (symlink-basename (concatenate 'string dir "device/driver")))
                (label (format nil "~A [~A]" id state)))
           (push (make-instance 'hw-device
                   :subsystem :net
                   :id id
                   :name label
                   :driver driver
                   :summary (format nil "~A  [~A]~@[  ~D Mbps~]~@[  (~A)~]"
                                    id state (and spd (plusp spd) spd) driver)
                   :attributes (remove nil
                                       (list (cons "Interface" id)
                                             (cons "State" state)
                                             (when (and mac (plusp (length mac))) (cons "MAC" mac))
                                             (when mtu (cons "MTU" (format nil "~D" mtu)))
                                             (when (and spd (plusp spd)) (cons "Link Speed" (format nil "~D Mbps" spd)))
                                             (when rx (cons "RX Total" (format-bytes-short rx)))
                                             (when tx (cons "TX Total" (format-bytes-short tx)))
                                             (cons "Driver" (or driver "virtual"))
                                             (cons "Sysfs" dir))))
                 res)))
       #p"/sys/class/net/" :files :as-files :directories :as-files :classify-symlinks nil))
    (sort res #'string< :key #'hw-device-id)))

(defun scan-device-tree ()
  "Scan Linux /sys hardware buses and return an alist of (subsystem-label . devices)."
  (list (cons :drm (scan-drm-devices))
        (cons :block (scan-block-devices))
        (cons :net (scan-net-devices))
        (cons :pci (scan-pci-devices))
        (cons :usb (scan-usb-devices))))

(defun subsystem-display-title (subsys count)
  (format nil "~A (~D)"
          (case subsys
            (:drm "Display / DRM")
            (:block "Storage / Block")
            (:net "Network Interfaces")
            (:pci "PCI / PCIe Bus")
            (:usb "USB Bus")
            (t (string-capitalize (symbol-name subsys))))
          count))

(defun device-tree-groups (groups)
  "Convert SCAN-DEVICE-TREE output into UI-TREE row structure."
  (loop for (subsys . devs) in groups
        collect (list* subsys (subsystem-display-title subsys (length devs))
                       (loop for d in devs
                             collect (list d (hw-device-summary d))))))
