---
title: 'An Offline Library on a Raspberry Pi'
subtitle: 'How would I look anything up?'
description: "If the power and internet went out for a few weeks, how would you look anything up? I put all of Wikipedia (and about 20 other references) on a Raspberry Pi that turns itself into a Wi-Fi hotspot when the router dies. Here's every command - plus the one piece I'd call non-negotiable."
date: 2026-12-27
featured_image: '/images/post/offline-library/preview.webp'
categories: 
  - "DIY#RaspberryPi"
published: true
---

{% include toc.html %}

{% include tip.html content="I did this on a Raspberry Pi 4 (2GB) with a 512GB microSD card. The same steps work on a Pi 5, or with an SSD in place of the big card." %}

<h2>Why I Wanted This</h2>

This started as a "what if" exercise. If a big storm (or a bad enough cyber attack) knocked out power and internet around here for a few weeks, what would we actually do?

Water, heat and food were the obvious parts and I worked through those first. The one that kept bugging me was simpler: how would I look anything up?

How do you treat a bad burn? What's the oil spec for the generator? Is this mushroom going to kill me? (OK, probably not that one.)

I'm not building a bunker. But "what if the internet is gone for a month" turned out to be a great excuse to learn something, and I had a spare Raspberry Pi 4 sitting in a drawer.

Outages weren't the only thing on my mind, though. I also wanted something I could take hiking, camping or just out on the road, and keep running for days off a power bank or solar. You don't need a disaster to lose the internet out there.

You can buy a box that does this. I wanted to understand how it works - every piece of it - so that if something breaks when it matters, I can fix it.

<h2>What You End Up With</h2>

- A Raspberry Pi serving all of English Wikipedia (with pictures), WikiMed, MedlinePlus, iFixit and about 20 other references, searchable from any browser
- At home, it's just another device on your Wi-Fi at **http://library.local**
- When your router dies, it turns itself into a Wi-Fi network called "Library" and any phone can browse **http://library**
- A folder for your own PDFs (generator manual, that kind of thing)
- Password SSH, so you can manage it from any phone or laptop when you need to

All of it runs on about 5W, which means a power station or even a big USB-C power bank keeps it going for a long time.

<h2>How Hard Is This?</h2>

I'd call it 3/10. If you've flashed an SD card and typed a command into a terminal before, you're fine. Every command is below, ready to copy and paste, and every step ends with a check so you know it worked before moving on. Heck, if you don't even care how it works, you can jump right to [the "Just Want It Installed?" section](#just-want-it-installed) and it's pretty much an automated installation.

Time-wise it's about an hour of hands-on work, then an overnight download. Wikipedia alone is around 118GB and pulling it over Wi-Fi took mine about 5 hours.

<h2>What You Need</h2>

- A Raspberry Pi 4 or 5 (2GB of RAM is plenty)
- The official USB-C power supply for that Pi
- A 512GB microSD card, or a smaller card plus an SSD (the library is about 150GB, and you'll want room to grow)
- A microSD card reader for your computer
- A Mac or PC to flash the card and SSH from
- Your home Wi-Fi name and password
- A case with a heatsink or fan (a Pi working through a 118GB download gets warm)

You don't need an Ethernet cable, a monitor or a keyboard. Everything happens over Wi-Fi and SSH.

{% include tip.html content="Big microSD cards are a favorite of counterfeiters. A fake 512GB card will happily accept a 118GB download and quietly corrupt it. If you want to be sure, test it with f3 before you start (on a Mac: brew install f3, then f3write and f3read)." %}

<h2 id="just-want-it-installed">Just Want It Installed?</h2>

If you don't care how it works and just want the thing running, everything in this post is also in a GitHub repo with a one-command installer: [bubbafat/offline-library-pi](https://github.com/bubbafat/offline-library-pi).

1. Do Step 1 (flash the card) and the first half of Step 2 (SSH in and update).
2. Run this on the Pi:

   ```bash
   curl -fsSL https://raw.githubusercontent.com/bubbafat/offline-library-pi/v1.0.0/install.sh | sudo bash
   ```

   It asks for a hotspot password, does everything in Steps 3 and 4 for you, and starts the Step 5 download in the background.

3. Once the first file is in, pick up at Step 6. Don't skip Steps 7 and 8 - the router test and the phone setup are the parts that matter when the internet is actually gone.

{% include tip.html content="Piping a script from the internet into sudo bash means trusting whoever wrote it (me, in this case). If that makes you a little twitchy, good. Download it, read it, then run it - or keep reading, because the rest of this post is exactly what it does." %}

The read-it-first version:

```bash
curl -fsSLO https://raw.githubusercontent.com/bubbafat/offline-library-pi/v1.0.0/install.sh
less install.sh
sudo bash install.sh
```

The command points at a fixed version (v1.0.0), so what you read is what you run, even if I change the repo later.

<h2>How It Fits Together</h2>

There are only a few moving parts, and none of them are complicated on their own.

The content is a set of ZIM files. A ZIM file is a whole website (Wikipedia, iFixit, a Stack Exchange site) squashed into one compressed, searchable file. The Kiwix project publishes them for free and refreshes the big ones every few months.

Kiwix-serve reads those files and serves them as ordinary web pages, search box included. It runs in a Docker container, next to a tiny nginx container that serves a folder of your own PDFs.

The Wi-Fi is the interesting part. The Pi has exactly one Wi-Fi radio, and that radio can either join your home network or broadcast its own. Not both.

At home you want it on your network, so it can download content and you can reach it from the couch. When the router dies, you want it broadcasting. So the radio has to switch jobs ... and it has to do that by itself, because the moment you need the switch is the moment you can't SSH in to make it.

That's what the watchdog is for. Every 90 seconds it checks whether the Wi-Fi is connected to anything. If it's been disconnected for about 3 minutes, it switches the radio over to a hotspot called "Library".

I'd call the watchdog the one non-negotiable piece. Without it, a Pi that boots somewhere without your home Wi-Fi is a brick you can't talk to (ask me how I figured that out ... on paper, thankfully).

The last piece is the name. While it's running the hotspot, the Pi also hands out addresses to the phones that join it, which means it can answer to the name "library". Nobody has to remember 10.42.0.1 (although that works too).

![Flowchart: after two missed checks the Pi turns on the Library hotspot](/images/post/offline-library/watchdog-flow.webp)

A single dropped check doesn't count. The radio only switches after two misses in a row, so a router reboot or a Wi-Fi blip won't knock it off your network.

<h2>Step 1 - Flash the SD Card</h2>

1. Download and install [Raspberry Pi Imager](https://www.raspberrypi.com/software/) on your computer.
2. Put the microSD card in your card reader and plug it in.
3. Run Imager.
4. For the device, choose your Pi (Raspberry Pi 4 for me).
5. For the OS, choose "Raspberry Pi OS (other)", then "Raspberry Pi OS Lite (64-bit)". Lite has no desktop, which is exactly what a server wants.
6. For storage, choose the microSD card. Make sure you get the right drive - this WILL erase it.
7. When it offers OS customization, edit the settings:
   - Hostname: library
   - Username and password: your choice (you'll use these to SSH in, so write them down)
   - Wi-Fi: your home network name and password, with the Wi-Fi country set to yours
   - Locale: your time zone and keyboard
   - SSH: enabled, with password authentication
8. Write the card.

![Raspberry Pi Imager's username screen with the username set to library](/images/post/offline-library/imager-username.webp)

I went with password login on purpose. In a real outage I want to be able to fix this from whatever device is charged - my phone, my wife's phone, an old laptop - without worrying about whether it has my SSH key on it.

{% include tip.html content="Your Wi-Fi details go in now even though the hotspot comes later. The Pi uses your home network for setup and downloads, and only switches to the hotspot when it can't find it." %}

<h3 class="h4 no-toc">Check</h3>

Let Imager verify the card when it offers. When it says the write and verify are done, you're good. The card will look tiny on your computer afterward (it only shows the small boot partition). That's normal - the system grows to fill the whole card on first boot.

<h2>Step 2 - First Boot and Checks</h2>

Put the card in the Pi, plug in the power and give it a few minutes. The first boot is slow because it's expanding the system to fill the card.

Then, from a terminal on your computer (swap in the username you picked):

```bash
ssh library@library.local
```

Type yes if it asks about the host's fingerprint, then your password.

{% include tip.html content="If library.local isn't found, find the Pi's address in your router's list of connected devices and use that instead, something like ssh library@192.168.1.47." %}

Once you're in, bring everything up to date. This takes a few minutes and ends with a reboot (which will kick you out - just SSH back in after a minute or two):

```bash
sudo apt update && sudo apt full-upgrade -y && sudo reboot
```

<h3 class="h4 no-toc">Check</h3>

After you SSH back in, run these three:

```bash
df -h /
free -h
nmcli dev status
```

Here's what mine looked like:

```text
Filesystem      Size  Used Avail Use% Mounted on
/dev/mmcblk0p2  470G  3.7G  447G   1% /
               total        used        free      shared  buff/cache   available
Mem:           1.8Gi       166Mi       1.5Gi       5.6Mi       192Mi       1.6Gi
Swap:          1.8Gi          0B       1.8Gi
DEVICE         TYPE      STATE                   CONNECTION
wlan0          wifi      connected               netplan-wlan0-MyHomeWiFi
lo             loopback  connected (externally)  lo
p2p-dev-wlan0  wifi-p2p  disconnected            --
eth0           ethernet  unavailable             --
```

Notice three things:

- The size is close to the full card (470G on a 512GB card). If it's tiny, the first boot didn't finish expanding - reboot and check again.
- There's at least 2GB of memory. Kiwix doesn't need more than that.
- wlan0 is connected to your network. This also confirms NetworkManager is running the Wi-Fi, which the setup script depends on. eth0 showing unavailable is fine - there's no cable plugged in.

<h2>Step 3 - Create the Kit Files</h2>

The whole thing is seven small files: a Docker Compose file, an nginx config, the list of content to download, and four scripts. Rather than downloading anything, you'll paste each one straight into the Pi.

Start by making a folder for them:

```bash
mkdir -p ~/kiwix-pi && cd ~/kiwix-pi
```

Then paste each block below into your SSH session, one at a time, and press Enter. Each block writes one file. Nothing runs yet.

{% include tip.html content="Paste each block whole, from the cat line through the closing KIT_EOF line. If you miss the last line, the terminal sits there waiting for it - just paste KIT_EOF on its own line and press Enter." %}

<h3>docker-compose.yml</h3>

This runs two containers: Kiwix on port 80 (so the address needs no port number) and nginx on port 8081 for your PDFs.

```bash
cat > docker-compose.yml <<'KIT_EOF'
services:
  kiwix:
    image: ghcr.io/kiwix/kiwix-serve:latest
    container_name: kiwix
    restart: unless-stopped
    volumes:
      - /srv/library/zim:/data:ro
    ports:
      - "80:8080"          # http://<pi>/  (hotspot: http://10.42.0.1/)
    command: '*.zim'

  docs:
    image: nginx:alpine
    container_name: library-docs
    restart: unless-stopped
    volumes:
      - /srv/library/docs:/usr/share/nginx/html:ro
      - ./nginx-docs.conf:/etc/nginx/conf.d/default.conf:ro
    ports:
      - "8081:80"          # your own PDFs/manuals: http://<pi>:8081/
KIT_EOF
```

<h3>nginx-docs.conf</h3>

This just tells nginx to show a clickable file listing.

```bash
cat > nginx-docs.conf <<'KIT_EOF'
server {
    listen 80;
    root /usr/share/nginx/html;
    charset utf-8;

    location / {
        autoindex on;
        autoindex_exact_size off;
        autoindex_localtime on;
    }
}
KIT_EOF
```

<h3>zims.list</h3>

The list of what to download. We'll go through it in Step 5, so for now just paste it.

```bash
cat > zims.list <<'KIT_EOF'
# category        name prefix (the date suffix is resolved automatically)
# Lines starting with # are skipped. Anything after the name is ignored.

# --- Core reference ---
wikipedia         wikipedia_en_all_maxi              full English Wikipedia with images (100+ GB)
wikipedia         wikipedia_en_medicine_maxi         WikiMed medical encyclopedia
zimit             medlineplus.gov_en_all             MedlinePlus health and drug info
wiktionary        wiktionary_en_all_nopic            dictionary
wikivoyage        wikivoyage_en_all_maxi             travel/regional info
wikibooks         wikibooks_en_all_maxi              textbooks and how-tos

# --- Fixing things ---
ifixit            ifixit_en_all                      repair guides
other             appropedia_en_all_maxi             DIY and off-grid tech
stack_exchange    diy.stackexchange.com_en_all       home improvement Q&A
stack_exchange    mechanics.stackexchange.com_en_all car repair Q&A
stack_exchange    electronics.stackexchange.com_en_all
stack_exchange    ham.stackexchange.com_en_all       amateur radio Q&A
stack_exchange    raspberrypi.stackexchange.com_en_all
stack_exchange    askubuntu.com_en_all               Linux help (for when the Pi misbehaves)
other             archlinux_en_all_maxi              Arch Wiki, general Linux reference

# --- Living without services ---
stack_exchange    cooking.stackexchange.com_en_all
stack_exchange    gardening.stackexchange.com_en_all
stack_exchange    outdoors.stackexchange.com_en_all
stack_exchange    pets.stackexchange.com_en_all
other             zimgit-post-disaster_en            curated disaster-recovery docs
other             zimgit-medicine_en
other             zimgit-water_en
other             zimgit-food-preparation_en

# --- Just for fun ---
stack_exchange    photo.stackexchange.com_en_all

# --- Optional, very large ---
# gutenberg       gutenberg_en_all                   Project Gutenberg books
KIT_EOF
```

<h3>fetch-zims.sh</h3>

The downloader. For each line in the list it finds the newest version on the Kiwix mirror, skips anything you already have, resumes a download that got interrupted, checks the checksum, and deletes the old version once the new one is safe. It's safe to run as often as you like.

```bash
cat > fetch-zims.sh <<'KIT_EOF'
#!/usr/bin/env bash
# Download (or update) the ZIM files listed in zims.list.
# Picks the newest dated version of each, resumes partial downloads,
# verifies checksums when the mirror provides them, removes older
# versions after a successful download, and restarts kiwix after each
# finished file so new content shows up right away.
#
# Usage: sudo ./fetch-zims.sh [path/to/zims.list]
set -euo pipefail

# Only one copy at a time: two runs would write the same partial file.
exec 9>/run/fetch-zims.lock
flock -n 9 || { echo "fetch-zims is already running" >&2; exit 1; }

LIST="${1:-/opt/library/zims.list}"
ZIM_DIR="${ZIM_DIR:-/srv/library/zim}"
BASE="https://download.kiwix.org/zim"
missing=()

[[ -f "$LIST" ]] || { echo "List not found: $LIST" >&2; exit 1; }
mkdir -p "$ZIM_DIR"

while read -r category name _; do
  [[ -z "${category:-}" || "$category" == \#* ]] && continue

  name_re=$(printf '%s' "$name" | sed 's/[.]/\\./g')
  latest=$(curl -fsSL "$BASE/$category/" \
    | grep -oE "href=\"${name_re}_[0-9]{4}-[0-9]{2}\.zim\"" \
    | sed -E 's/^href="(.*)"$/\1/' | sort -u | tail -n1 || true)

  if [[ -z "$latest" ]]; then
    echo "!! Not found on mirror: $category/$name (skipping)"
    missing+=("$category/$name")
    continue
  fi

  if [[ -f "$ZIM_DIR/$latest" ]]; then
    echo "ok $latest (already current)"
    continue
  fi

  url="$BASE/$category/$latest"

  # Rough free-space check before starting a big download.
  size=$(curl -fsSIL "$url" | awk 'tolower($1)=="content-length:" {v=$2} END {gsub("\r","",v); print v+0}')
  avail=$(df --output=avail -B1 "$ZIM_DIR" | tail -n1)
  if (( size > 0 && size > avail )); then
    echo "!! Not enough space for $latest ($((size/1024/1024/1024)) GB needed)" >&2
    continue
  fi

  echo ">> Downloading $latest ($((size/1024/1024)) MB)"
  curl -fL --retry 5 --retry-delay 10 -C - -o "$ZIM_DIR/$latest.part" "$url"

  if expected=$(curl -fsSL "$url.sha256" 2>/dev/null | awk '{print $1}') && [[ -n "$expected" ]]; then
    actual=$(sha256sum "$ZIM_DIR/$latest.part" | awk '{print $1}')
    if [[ "$expected" != "$actual" ]]; then
      echo "!! Checksum mismatch for $latest; removing partial file" >&2
      rm -f "$ZIM_DIR/$latest.part"
      continue
    fi
    echo "   checksum ok"
  fi

  mv "$ZIM_DIR/$latest.part" "$ZIM_DIR/$latest"

  # Remove older versions of the same title.
  for old in "$ZIM_DIR/${name}"_*.zim; do
    if [[ -e "$old" && "$old" != "$ZIM_DIR/$latest" ]]; then
      echo "   removing old $(basename "$old")"
      rm -f "$old"
    fi
  done

  # kiwix only loads files it sees at startup, so restart it now.
  docker restart kiwix >/dev/null 2>&1 || true
done < "$LIST"

if (( ${#missing[@]} )); then
  echo
  echo "Titles not found (names may have changed; browse https://library.kiwix.org):"
  printf '  %s\n' "${missing[@]}"
fi
echo "Done."
KIT_EOF
```

<h3>library-mode</h3>

The switch for the Wi-Fi radio: home, hotspot, auto (home when it can, hotspot when it can't) and status.

```bash
cat > library-mode <<'KIT_EOF'
#!/usr/bin/env bash
# Switch the Pi's single Wi-Fi radio between your home network and the Library hotspot.
#
#   library-mode status    show what wlan0 is doing
#   library-mode home      join home Wi-Fi; hotspot off
#   library-mode hotspot   broadcast the Library hotspot now (drops home Wi-Fi)
#   library-mode auto      prefer home Wi-Fi; fall back to the hotspot when it's gone
#
# Switching over an SSH session on Wi-Fi will drop that session. That's expected:
# the change is applied in the background so it completes anyway.
set -euo pipefail

HOT=library-hotspot
[[ $EUID -eq 0 ]] || exec sudo "$0" "$@"

home_con() {
  nmcli -t -f NAME,TYPE con show \
    | awk -F: -v hot="$HOT" '$2=="802-11-wireless" && $1!=hot {print $1; exit}'
}

detach() {  # run nmcli changes after this shell (and SSH) can go away
  nohup bash -c "sleep 2; $1" >/var/log/library-mode.log 2>&1 &
}

HOME_CON="$(home_con || true)"

case "${1:-status}" in
  status)
    nmcli -t -f DEVICE,STATE,CONNECTION dev status | grep '^wlan0' || true
    echo "home profile:    ${HOME_CON:-<none found>}"
    nmcli -g connection.autoconnect,connection.autoconnect-priority con show "$HOT" 2>/dev/null \
      | paste -sd' ' | sed 's/^/hotspot autoconnect\/priority: /' || echo "hotspot profile missing (run setup.sh)"
    ;;
  home)
    [[ -n "$HOME_CON" ]] || { echo "No home Wi-Fi profile found." >&2; exit 1; }
    nmcli con modify "$HOT" connection.autoconnect no
    nmcli con modify "$HOME_CON" connection.autoconnect yes connection.autoconnect-priority 10
    detach "nmcli con down '$HOT' || true; nmcli con up '$HOME_CON'"
    echo "Switching to home Wi-Fi ($HOME_CON)."
    ;;
  hotspot)
    nmcli con modify "$HOT" connection.autoconnect yes connection.autoconnect-priority 100
    [[ -n "$HOME_CON" ]] && nmcli con modify "$HOME_CON" connection.autoconnect no
    detach "nmcli con up '$HOT'"
    echo "Switching to hotspot. Join the Library network, then browse http://10.42.0.1/"
    ;;
  auto)
    [[ -n "$HOME_CON" ]] || { echo "No home Wi-Fi profile found." >&2; exit 1; }
    nmcli con modify "$HOME_CON" connection.autoconnect yes connection.autoconnect-priority 10
    nmcli con modify "$HOT" connection.autoconnect yes connection.autoconnect-priority 0
    echo "Auto mode: home Wi-Fi when it's available, hotspot when it isn't."
    echo "Once the hotspot takes over it stays up; run 'library-mode home' when power is back."
    ;;
  *)
    sed -n '2,10p' "$0"; exit 1 ;;
esac
KIT_EOF
```

<h3>library-watchdog</h3>

The failsafe from earlier. If the Wi-Fi has been disconnected for two checks in a row (about 3 minutes), it turns on the hotspot.

```bash
cat > library-watchdog <<'KIT_EOF'
#!/usr/bin/env bash
# Failsafe: if wlan0 has been disconnected for ~3 minutes, bring up the hotspot.
# Guarantees the Pi is reachable (join "Library", ssh to 10.42.0.1) when it boots
# away from home or the home router dies, whatever mode it was left in.
# Runs every 90 s from library-watchdog.timer; two misses in a row triggers it.
set -uo pipefail

COUNT_FILE=/run/library-watchdog.misses
state=$(nmcli -t -f DEVICE,STATE dev status | awk -F: '$1=="wlan0" {print $2}')

if [[ "$state" == "connected" ]]; then
  rm -f "$COUNT_FILE"
  exit 0
fi

misses=$(( $(cat "$COUNT_FILE" 2>/dev/null || echo 0) + 1 ))
echo "$misses" > "$COUNT_FILE"

if (( misses >= 2 )); then
  logger -t library-watchdog "wlan0 '$state' for ~3 min; starting hotspot"
  nmcli con up library-hotspot && rm -f "$COUNT_FILE"
fi
KIT_EOF
```

<h3>setup.sh</h3>

The one-time setup. It installs Docker, starts both containers, creates the hotspot (switched off for now, so your SSH session keeps working), sets up the "library" name, installs the watchdog, and schedules a monthly content refresh.

```bash
cat > setup.sh <<'KIT_EOF'
#!/usr/bin/env bash
# One-time setup for the offline library Pi.
# Run on Raspberry Pi OS Lite (64-bit). Content goes in /srv/library (an SSD mounted
# there, or just a folder on a large SD card).
#
# Usage: sudo SSID="Library" ./setup.sh      (you'll be prompted for the Wi-Fi password)
set -euo pipefail

SSID="${SSID:-Library}"
APP_DIR=/opt/library
DATA_DIR=/srv/library
HERE="$(cd "$(dirname "$0")" && pwd)"

[[ $EUID -eq 0 ]] || { echo "Run with sudo." >&2; exit 1; }

# 1. Storage sanity check -----------------------------------------------------
if ! mountpoint -q "$DATA_DIR"; then
  echo ">> $DATA_DIR is not a separate drive; content will live on the SD card."
  df -h / | tail -n1 | awk '{print "   Free space on card: " $4}'
fi
mkdir -p "$DATA_DIR/zim" "$DATA_DIR/docs"

# 2. Docker -------------------------------------------------------------------
if ! command -v docker >/dev/null; then
  echo ">> Installing Docker"
  curl -fsSL https://get.docker.com | sh
fi

# 3. App files + containers ---------------------------------------------------
mkdir -p "$APP_DIR"
install -m 0644 "$HERE/docker-compose.yml" "$HERE/nginx-docs.conf" "$HERE/zims.list" "$APP_DIR/"
install -m 0755 "$HERE/fetch-zims.sh" "$APP_DIR/"
( cd "$APP_DIR" && docker compose up -d )

# 4. Wi-Fi hotspot profile (wlan0) ---------------------------------------------
# Created but NOT switched on, so setup and downloads can run over home Wi-Fi.
# Switch later with:  library-mode hotspot | auto | home
install -m 0755 "$HERE/library-mode" /usr/local/bin/library-mode
if [[ -z "${PASS:-}" ]]; then
  read -rsp "Hotspot password (8+ chars): " PASS; echo
fi
(( ${#PASS} >= 8 )) || { echo "Password too short." >&2; exit 1; }

command -v raspi-config >/dev/null && raspi-config nonint do_wifi_country US || true
nmcli radio wifi on
grep -qx library-hotspot <<<"$(nmcli -t -f NAME con show)" && nmcli con delete library-hotspot
nmcli con add type wifi ifname wlan0 con-name library-hotspot autoconnect no ssid "$SSID" \
  802-11-wireless.mode ap 802-11-wireless.band bg ipv4.method shared \
  wifi-sec.key-mgmt wpa-psk wifi-sec.psk "$PASS" >/dev/null

# 4a. Let phones on the hotspot reach the Pi as http://library -------------
apt-get install -y dnsmasq-base tmux >/dev/null
mkdir -p /etc/NetworkManager/dnsmasq-shared.d
printf 'address=/library/10.42.0.1\naddress=/library.lan/10.42.0.1\n' \
  > /etc/NetworkManager/dnsmasq-shared.d/library.conf

# 4b. Watchdog: never end up unreachable ---------------------------------------
install -m 0755 "$HERE/library-watchdog" /usr/local/bin/library-watchdog
cat > /etc/systemd/system/library-watchdog.service <<'EOF'
[Unit]
Description=Start the Library hotspot if Wi-Fi is down
After=NetworkManager.service

[Service]
Type=oneshot
ExecStart=/usr/local/bin/library-watchdog
EOF
cat > /etc/systemd/system/library-watchdog.timer <<'EOF'
[Unit]
Description=Check Wi-Fi every 90 seconds

[Timer]
OnBootSec=90s
OnUnitActiveSec=90s

[Install]
WantedBy=timers.target
EOF
systemctl daemon-reload
systemctl enable --now library-watchdog.timer

# 5. Pi 5 on a power bank: allow full USB current for the SSD ------------------
CFG=/boot/firmware/config.txt
if [[ -f "$CFG" ]] && ! grep -q '^usb_max_current_enable=1' "$CFG"; then
  printf '\n# Let the SSD draw full current on non-5A supplies (power banks)\nusb_max_current_enable=1\n' >> "$CFG"
  echo ">> Added usb_max_current_enable=1 (takes effect after reboot)"
fi

# 6. Monthly content refresh (1st of the month, 3am) --------------------------
cat > /etc/cron.d/library-update <<EOF
0 3 1 * * root $APP_DIR/fetch-zims.sh $APP_DIR/zims.list >> /var/log/library-update.log 2>&1
EOF

cat <<EOF

Setup complete.
  Next: sudo $APP_DIR/fetch-zims.sh     (first run takes many hours)
  Home LAN:  http://$(hostname -I | awk '{print $1}')/
  Hotspot:   not on yet. When ready: library-mode hotspot   (or: library-mode auto)
             then join "$SSID" and browse http://library/   (manuals: :8081)
  Reboot once so the USB power setting applies.
EOF
KIT_EOF
```

<h3 class="h4 no-toc">Check</h3>

Make the scripts executable and list the folder:

```bash
chmod +x setup.sh fetch-zims.sh library-mode library-watchdog && ls -l
```

You should see all seven files, with these exact sizes (if a size is off, that file didn't paste cleanly - paste its block again):

| File | Size (bytes) |
| --- | --- |
| docker-compose.yml | 567 |
| nginx-docs.conf | 189 |
| zims.list | 1944 |
| fetch-zims.sh | 2841 |
| library-mode | 2472 |
| library-watchdog | 800 |
| setup.sh | 4016 |

<h2>Step 4 - Run the Setup</h2>

From the same folder:

```bash
sudo SSID="Library" ./setup.sh
```

You can change "Library" to whatever you want the hotspot to be called. Installing Docker takes a few minutes, and then it stops and asks you for a hotspot password.

Pick one you can type on a phone keyboard (8 characters minimum) and write it down next to the Pi's login password. In an outage, the one place it won't be is your password manager's sync.

{% include tip.html content="The setup sets the Wi-Fi country to US. If you're somewhere else, change the US in the raspi-config line of setup.sh before you run it." %}

When it finishes, reboot once:

```bash
sudo reboot
```

<h3 class="h4 no-toc">Check</h3>

SSH back in and run:

```bash
sudo docker ps
library-mode status
```

docker ps should list two containers, kiwix and library-docs. Don't worry if kiwix isn't happy yet - it has nothing to serve until the first file lands in Step 5.

library-mode status should show wlan0 connected to your home network, and the hotspot profile with autoconnect set to no. That's what you want for now: the hotspot exists, but it stays out of the way while you set everything up.

<h2>Step 5 - Pick and Download Content</h2>

<h3>Choosing what to download</h3>

The list from Step 3 lives at /opt/library/zims.list. Each line is a folder on the Kiwix mirror and the name of a title, and the downloader works out the newest version by itself. Here's roughly what's in mine:

| Group | What's in it | Rough size |
| --- | --- | --- |
| Core reference | Wikipedia with images, WikiMed, MedlinePlus, Wiktionary, Wikivoyage, Wikibooks | 130GB+, almost all of it Wikipedia |
| Fixing things | iFixit, Appropedia, and the Stack Exchange sites for home repair, cars, electronics, ham radio, Raspberry Pi and Ubuntu, plus the Arch Wiki | 20-30GB |
| Living without services | Stack Exchange cooking, gardening, outdoors and pets, plus a few small disaster-prep collections | a few GB |
| Just for fun | Photography Stack Exchange | small |

All in, that's somewhere around 150-170GB. The downloader prints the exact size of each file before it starts.

To change the list:

```bash
sudo nano /opt/library/zims.list
```

Put a # at the start of a line to skip that title. Ctrl-O then Enter saves, Ctrl-X exits.

{% include tip.html content="Want something that isn't in my list? Browse library.kiwix.org, find the title, and copy its folder and name (everything before the _2026-xx.zim date) into a new line." %}

<h3>Starting the download</h3>

This runs for hours, so start it inside tmux. That way it keeps going when your laptop sleeps or the SSH session drops:

```bash
tmux new -s fetch
```

Then, inside tmux:

```bash
sudo /opt/library/fetch-zims.sh
```

Watch the first few lines. You should see something like this:

```text
>> Downloading wikipedia_en_all_maxi_2026-08.zim (121515 MB)
  % Total    % Received % Xferd  Average Speed   Time    Time     Time  Current
                                 Dload  Upload   Total   Spent    Left  Speed
  0  118G    0 50.4M    0     0  6650k      0  5:11:49  0:00:07  5:11:42 7122k
```

That's 118GB at about 6.6 MB/s, or a little over 5 hours, for Wikipedia alone. The rest of the list is much smaller. I started mine in the morning and it was done by the next day.

Now press Ctrl-b, then d. That detaches from tmux and leaves the download running. You can close the terminal, go to bed, whatever.

<h3 class="h4 no-toc">Check</h3>

Whenever you're curious:

```bash
tmux attach -t fetch
```

(Ctrl-b, then d to leave again.) In another session you can watch the files arrive:

```bash
ls -lh /srv/library/zim
df -h /
```

When it's done you'll see Done. at the bottom, sometimes with a short list above it:

```text
Titles not found (names may have changed; browse https://library.kiwix.org):
  zimit/fas-military-medicine_en
  other/wikem_en_all_maxi
```

That's not an error. Kiwix renames and retires titles now and then, and the two above are ones that were in my original list and had been retired. Look the title up on library.kiwix.org. If it moved, fix its line and run the downloader again (it skips everything you already have). If it's gone, delete the line so the monthly refresh stops looking for it.

{% include tip.html content="The first time through I couldn't figure out why searches came up empty halfway through the download. Kiwix only loads the files it sees when it starts, and it started during setup, when the folder was empty. The downloader now restarts Kiwix after every file it finishes, so things show up as they arrive." %}

<h2>Step 6 - Try It at Home</h2>

You don't have to wait for the whole download. As soon as the first file finishes, open a browser on any device on your home Wi-Fi and go to:

```text
http://library.local
```

(Notice that's http, not https. There's no certificate, and it doesn't need one.)

![The Kiwix home page at library.local showing the library's titles as tiles](/images/post/offline-library/library-home.webp)

Each tile is one title. Click into one and use the search box at the top.

![The Post Disaster Resource Library open in the browser, listing its emergency guides](/images/post/offline-library/library-title.webp)

<h3>Add your own documents</h3>

The second container serves whatever you put in /srv/library/docs. I put in the manuals for our generator, furnace and radios - basically anything I'd otherwise go looking for online.

{% include tip.html content="Don't put anything private in this folder. The page on port 8081 has no password, so anyone on your home Wi-Fi or the Library hotspot can read whatever is in it." %}

From your computer, copy files to the Pi:

```bash
scp ~/Downloads/generator-manual.pdf library@library.local:~
```

Then, on the Pi, move them into place:

```bash
sudo mv ~/*.pdf /srv/library/docs/
```

Subfolders are fine. They show up at http://library.local:8081.

<h3 class="h4 no-toc">Check</h3>

Search for something real and specific, something you'd actually need in an outage. If the article comes up with its pictures, you're done with the hard part.

If the home page is empty, give Kiwix a kick:

```bash
sudo docker restart kiwix
```

<h2>Step 7 - Turn On the Hotspot Fallback</h2>

Right now the hotspot exists but nothing will ever pick it on purpose. Auto mode fixes that: the Pi prefers your home Wi-Fi, and falls back to the hotspot when your home Wi-Fi isn't there.

```bash
library-mode auto
```

That's the mode to leave it in. Day to day it's a normal device on your network, and the monthly content refresh keeps working.

But I wouldn't trust it until I'd watched it work. So let's break something on purpose.

<h3>Check: pull the plug on your router</h3>

1. Unplug your router. (Warn the family first.)
2. Wait about 4 minutes. The watchdog checks every 90 seconds and wants two misses in a row, so it won't switch on the first blip.
3. On your phone, open the Wi-Fi settings. You should see a network called Library. Join it with the hotspot password.
4. Open a browser and go to http://library. You should get the same home page you saw in Step 6.
5. Try SSH from your phone or laptop: ssh library@10.42.0.1.

{% include tip.html content="Your phone may complain that Library has no internet connection and offer to switch back to cellular. Tell it to stay connected. Everything you need is on the Pi." %}

<h3>Getting back to normal</h3>

Plug the router back in. The Pi doesn't switch back by itself - once the hotspot takes over it stays up, which is what you want in a real outage where the power might flicker back for ten minutes and then quit again.

While you're still connected over the hotspot, switch it home:

```bash
library-mode home
```

Your SSH session drops a couple of seconds later. That's expected - the Pi just left the network you were talking to it on. Rejoin your home Wi-Fi, SSH to library.local, and turn the fallback back on:

```bash
library-mode auto
```

If the test didn't work, library-mode status shows what the radio is doing, and you can always force the hotspot on by hand with library-mode hotspot.

<h2>Step 8 - Get Your Phones Ready</h2>

The Pi is ready. The phones are the part people skip, and in an outage you can't download an app or look up an address. Do these now, on every phone and tablet in the house.

1. Bookmark http://library and http://library:8081. Typing "library" by itself makes most phone browsers search the web for the word, so the bookmark saves you the http:// every time.
2. On an iPhone, open http://library in Safari, then Share, then Add to Home Screen. You get an icon that opens the library like an app.
3. Install an SSH app and test it while you're on home Wi-Fi (Termius or Blink on iPhone, Termux on Android).
4. Write the Pi's login and the hotspot password on paper and keep them with your other important papers.
5. Optional: install the Kiwix app and copy WikiMed onto the phone itself. That's your backup if the Pi is dead or out of reach.

{% include tip.html content="If a phone uses Private DNS (Android) or Private Relay (iPhone) in strict mode, it may ignore the Pi's &quot;library&quot; name. http://10.42.0.1 always works." %}

<h3>The one battery habit</h3>

If the Pi is running on a power station or power bank, shut it down before the battery runs flat:

```bash
sudo poweroff
```

Pulling the power on a running Pi is the classic way to corrupt an SD card. A dead card in the middle of an outage is exactly the scenario this whole project is supposed to prevent.

For what it's worth, the Pi draws somewhere around 3-7W. A 1kWh power station runs it for days, and a big USB-C power bank gets you through a night.

<h2>Keeping It Current</h2>

There's not much to do. Setup scheduled the downloader to run at 3am on the 1st of every month. Since it skips anything that's already current, most months it checks the mirror, finds nothing new, and goes back to sleep. When Kiwix publishes a new Wikipedia, it pulls it down and deletes the old one.

If you want to see what it did:

```bash
sudo tail -n 40 /var/log/library-update.log
```

To add a title later, add its line to /opt/library/zims.list and either wait for the 1st or run the downloader yourself (inside tmux if it's a big one):

```bash
sudo /opt/library/fetch-zims.sh
```

It's been sitting on a shelf humming along for about a month now. I hope the most it ever does is settle an argument at dinner.
