(define-module (systemic machines base)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader grub)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu home services guix)
  #:use-module (gnu home services shells)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu home-services gnupg)
  #:use-module (gnu home-services password-utils)
  #:use-module (gnu home-services ssh)
  #:use-module (gnu packages)
  #:use-module (gnu packages aidc)
  #:use-module (gnu packages cups)
  #:use-module (gnu packages emacs)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages wm)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services cups)
  #:use-module (gnu services dbus)
  #:use-module (gnu services desktop)
  #:use-module (gnu services networking)
  #:use-module (gnu services sound)
  #:use-module (gnu services ssh)
  #:use-module (gnu services xorg)
  #:use-module (gnu system)
  #:use-module (gnu system accounts)
  #:use-module (gnu system file-systems)
  #:use-module (gnu system keyboard)
  #:use-module (gnu system nss)
  #:use-module (gnu system shadow)
  #:use-module (guix channels)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (nongnu packages linux)
  #:use-module (systemic home git)
  #:use-module (systemic home rust)
  #:use-module (systemic home scheme)
  #:use-module (systemic home shell)
  #:use-module (systemic home typst)
  #:use-module (systemic home yaml)
  #:use-module ((systemic home clojure) #:prefix clojure:)
  #:use-module ((systemic home desktop) #:prefix desktop:)
  #:use-module ((systemic home emacs) #:prefix emacs:)
  #:use-module ((systemic home haskell) #:prefix haskell:)
  #:use-module ((systemic home idris) #:prefix idris:)
  #:use-module ((systemic home javascript) #:prefix javascript:)
  #:use-module ((systemic home kotlin) #:prefix kotlin:))

(define-public home
  (home-environment
   (services
    (append
     (list
      (service systemic-rust-service-type)
      (service systemic-shell-service-type)
      (service systemic-typst-service-type)
      (service systemic-yaml-service-type)
      (service home-gnupg-service-type
	       (home-gnupg-configuration
                (gpg-agent-config
                 (home-gpg-agent-configuration
                  (ssh-agent? #t)
                  (pinentry-flavor 'bemenu)))))
      (service
       home-ssh-service-type
       (home-ssh-configuration
        (toplevel-options
         '((match .
             "host * exec \"gpg-connect-agent UPDATESTARTUPTTY /bye\"")))))
      (service scheme-service-type)
      (simple-service
       'systemic-channel-service
       home-channels-service-type
       (list
        (channel
         (name 'systemic)
         (url "https://github.com/ReilySiegel/systemic")
         (introduction
          (make-channel-introduction
           "89ff5b4374e472194eff08f2a69153d5cde6784e"
           (openpgp-fingerprint
            "0FA2 FE4C 164F 60C6 7F6B  EA7E 508A 5AD0 A50F 88AF"))))))
      (simple-service
       'some-useful-env-vars-service
       home-environment-variables-service-type
       `(("GUILE_LOAD_PATH" .
          "$XDG_CONFIG_HOME/guix/current/share/guile/site/3.0:$GUILE_LOAD_PATH")
         ("GUILE_LOAD_COMPILED_PATH" .
          "$XDG_CONFIG_HOME/guix/current/lib/guile/3.0/site-ccache:$GUILE_LOAD_COMPILED_PATH")
         ("GUILE_AUTO_COMPILE" . "0")
         ("CC" . "gcc")
         ("PATH" . "$HOME/.local/bin:$HOME/.local/share/flatpak/exports/bin/:$PATH")
         ;; HACK: https://issues.guix.gnu.org/52672
         ("QTWEBENGINE_CHROMIUM_FLAGS" . "--disable-seccomp-filter-sandbox")))
      (service systemic-git-service-type))
     desktop:services
     clojure:services
     haskell:services
     idris:services
     javascript:services
     kotlin:services
     emacs:services))))

(define-public system
  (operating-system
    (kernel linux)
    (firmware (list linux-firmware))
    (host-name "base")
    (timezone "America/New_York")
    (locale "en_US.utf8")
    (keyboard-layout (keyboard-layout "us" #:options '("ctrl:nocaps")))

    (users (cons*
            (user-account
             (name "reily")
             (comment "Reily")
             (group "users")
             (home-directory "/home/reily")
             (supplementary-groups
              '("wheel" "netdev" "audio" "video" "input")))
            %base-user-accounts))
    (packages
     (append
      (list (specification->package "mesa"))
      %base-packages))
    (services
     (append
      (list
       ;; Needed for emacs-password-store-otp
       (simple-service 'zbar-dbus-service dbus-root-service-type (list zbar))
       (service openssh-service-type)
       (service network-manager-service-type)
       (service wpa-supplicant-service-type)
       (service modem-manager-service-type)
       (service usb-modeswitch-service-type)
       (service ntp-service-type)
       (service elogind-service-type)
       (service upower-service-type
                (upower-configuration
                 (critical-power-action 'power-off)))
       (service bluetooth-service-type
                (bluetooth-configuration
                 (auto-enable? #t)))
       (service screen-locker-service-type
                (screen-locker-configuration
                 (name "swaylock")
                 (program (file-append swaylock "/bin/swaylock"))
                 (using-pam? #t)
                 (using-setuid? #f)))
       (service cups-service-type
                (cups-configuration
                 (web-interface? #t)
                 (max-clients 1000)
                 (timeout 10)
                 (extensions (list cups-filters
                                   epson-inkjet-printer-escpr
                                   hplip-minimal)))))
      (modify-services %base-services
        (guix-service-type
         config =>
         (guix-configuration
          (inherit config)
          (substitute-urls
           (append (list
                    "https://cache-cdn.guix.moe"
                    ;; TODO: Re-enable when working
                    ;; "https://substitutes.nonguix.org"
                    "https://nonguix-proxy.ditigal.xyz")
                   %default-substitute-urls))
          (authorized-keys
           (append (list (plain-file "nonguix.pub"
                                     "(public-key
 (ecc
  (curve Ed25519)
  (q #C1FD53E5D4CE971933EC50C9F307AE2171A2D3B52C804642A7A35F84F3A4EA98#)))"))
                   %default-authorized-guix-keys)))))))
    (name-service-switch %mdns-host-lookup-nss)
    (bootloader
     (bootloader-configuration
      (bootloader grub-efi-bootloader)
      (targets (list "/boot/efi"))))
    (file-systems
     (cons* (file-system
              (device (file-system-label "btrfs-pool"))
              (mount-point "/")
              (type "btrfs")
              (options "subvol=rootfs"))
            (file-system
              (device (file-system-label "efi"))
              (mount-point "/boot/efi")
              (type "vfat"))
            %base-file-systems))))
