- [Setup](#setup)
  - [Setup static IPv4 addresses in the local machine and the raspberry pi.](#setup-static-ipv4-addresses-in-the-local-machine-and-the-raspberry-pi)
  - [Provision RPI](#provision-rpi)
    - [Nix](#nix)
    - [Cloudflare](#cloudflare)
  - [Install app in the RPI](#install-app-in-the-rpi)
  - [Backups](#backups)
  - [Configure Raspberry Pi connect](#configure-raspberry-pi-connect)
  - [Add / Renew bank logins](#add--renew-bank-logins)
  - [Running migrations](#running-migrations)
  - [Run locally with prod data](#run-locally-with-prod-data)
  - [Adding new tags](#adding-new-tags)
  - [Troubleshooting](#troubleshooting)


# Setup

## Setup static IPv4 addresses in the local machine and the raspberry pi.

```sh
# Lookup MAC address for this machine
# Look for `ether`, under `wlo1`
$ ifconfig

# Then go to the router's admin panel and map the MAC address to a static IP like 192.168.1.233
```

## Provision RPI

* Transfer SSH keys to the raspberry pi, to allow
  * running `ssh` and `scp` commands without having to type the password all the time
  * running the backup script as a cron job
```sh
ssh-copy-id dc@192.168.1.244
```

### Nix

* Install nix in both machines
* Enable nix flakes

* Make nix available during non-interactive SSH sessions.
  * Problem: when you run `ssh <ip> <command>`, and `.bashrc` is sourced, it'll exit early because there's a line that says:
    "If not running interactively, don't do anything"
    `nix copy` uses a non-interactive SSH login, so this is a problem.
    To verify it's a problem:
    ```
    $ ssh 192.168.1.244 -- nix --version
    bash: line 1: nix: command not found
    ```
    To fix it, we must add this line to `.bashrc` ABOVE the line with the early return:
    ```
    source /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh
    ```
    Verify it now works:
    ```
    $ ssh 192.168.1.244 -- nix --version
    nix (Nix) 2.30.2
    ```

* Allow copying packages from host to target machines
```sh
# Open nix.conf in the raspberry pi
sudo vim /etc/nix/nix.conf
# Add this line:
# NOTE: `= ["dc"]` will NOT work
trusted-users = dc
# Restart nix daemon
sudo systemctl restart nix-daemon

# Then, on the host machine, try copying the nix store path:
nix copy /nix/store/v7vjfr5s586kky2jqnyshbblzi8qhjbz-expenses-bundle --to ssh://dc@192.168.1.244
```

### Cloudflare

* Install `cloudflared` on the RPI following the instructions for Debian:
  https://developers.cloudflare.com/cloudflare-one/connections/connect-networks/downloads/

* Setup a remotely-managed tunnel using Zero Trust
  https://developers.cloudflare.com/cloudflare-one/connections/connect-networks/get-started/create-remote-tunnel/
  * In "Published Application Routes", setup 2 applications:
    * expenses.diogocastro.com -- http://localhost:8082
    * expenses-demo.diogocastro.com -- http://localhost:8083
  * In "Published Application Routes" > "Edit" > Additional application settings" > "Access", enable "Enforce Access JSON Web Token (JWT) validation"

* Setup a login method via Google OAuth2.0
  https://developers.cloudflare.com/cloudflare-one/identity/idp-integration/
  https://developers.cloudflare.com/cloudflare-one/identity/idp-integration/google/

* Go to "Access" > "Policies" to allow specific users to login
  https://developers.cloudflare.com/cloudflare-one/policies/access/policy-management/
  https://one.dash.cloudflare.com/8d4b450054bebd727ed6830294482a73/access/policies?tab=reusable
  * Setup 2 policies
    * "Expenses Policy": Include > Emails > diogo.filipe.acastro@gmail.com / sonia.d.c.barbosa@gmail.com
    * "Expenses Demo Policy": Include > Everyone

* Setup a public web application in Cloudflare using Google for authentication
  https://developers.cloudflare.com/cloudflare-one/applications/configure-apps/self-hosted-public-app/
  * Setup 2 apps
    * expenses.diogocastro.com
    * expenses-demo.diogocastro.com
  * Select the previously configured Login method
    * Select "instant auth"
  * Select the previously configured Access policy
  * In Advanced > Cookie Settings:
    * enable "HTTP Only"
    * enable "Enable binding cookie"
    * set `SameSite = lax`, to avoid redirect loops after logging in.
        * See: https://community.cloudflare.com/t/cloudflareaccess-com-redirect-loop/468169
        * See: https://developers.cloudflare.com/cloudflare-one/identity/authorization-cookie/#samesite-attribute

FAQ:

* How to logout?
  Go to: https://dfacastro.cloudflareaccess.com/cdn-cgi/access/logout
  https://developers.cloudflare.com/cloudflare-one/identity/users/session-management/#log-out-as-a-user

* How do I view all login attempts?
  * Go to Zero Trust > Logs > Access
  * https://one.dash.cloudflare.com/8d4b450054bebd727ed6830294482a73/logs/access?startDate=1761346800&endDate=1761523199

## Install app in the RPI

```sh
# Run this only once, to setup the database and event log
just rpi-overwrite-data

# Run this once to setup the demo
just rpi-setup-demo-service /home/dc/Dropbox/dotfiles/secrets/expenses-manager-demo-override.conf

# Run this on every deploy
just rpi-setup-service /home/dc/Dropbox/dotfiles/secrets/expenses-manager-override.conf
just rpi-deploy
```

## Backups

Add this anacron job to perform regular backups:

```sh
# NOTE: this will backup to Dropbox, Mega, and Nextcloud, so I need to set those up first
sudo bash -c "echo '5	10	expenses-backup	sudo -u dc /home/dc/Dropbox/Projects/Haskell/expenses/scripts/backup.sh' >> /etc/anacrontab"
```

Run the backup task manually:

```sh
sudo anacron -fnd expenses-backup
```

## Configure Raspberry Pi connect

* https://www.raspberrypi.com/documentation/services/connect.html
* https://connect.raspberrypi.com/devices

## Add / Renew bank logins

* Add new bank institutions to the config file.
  * NB: run [this script](../scripts/list-banks.sh) to get a list of supported institutions
* Launch the app, go to the Accounts page, click "Renew" to connect to the institution.
* The app will display the IDs of the accounts you connected to.
* Add those account IDs to the config file.


## Running migrations

```sh
just run-migration 9 true
just commit-migration

# If a migration goes wrong for some reason and we need to rollback:
just restore-latest-backup
just restore-backup 2026-06-02_13-25-58
```


## Run locally with prod data

```sh
just restore-dev-app-dir
just run
```

## Adding new tags

To register a new tag, add it to either the `allTagGroups` or the `ungroupedTags` sections in the config.
It'll then show up in the tag selection dropdown.


## Troubleshooting

The auth page for the Cetelem bank has a bug.
The "Aceitar" button to proceed after selecting a bank account is never enabled.


It's a CSP issue, the binding of the "Aceitar" button is an inline script that's never run.

To work around the issue, paste this in Chrome's dev console:

```
(() => {
  const btn   = document.querySelector('.approveBtn');
  const boxes = [...document.querySelectorAll("#accounts-table input[type='checkbox']")];
  const form  = document.querySelector('#dataModal form');
  const tbody = document.querySelector('#dataModal .selectedData');

  // Enable "Aceitar" when one or more accounts are selected
  const refresh = () => { btn.disabled = !boxes.some(b => b.checked); };
  boxes.forEach(b => b.addEventListener('change', refresh));
  refresh();

  // Do the same as the blocked script: fill the confirmation table and add "approvalData" to the form
  btn.addEventListener('click', () => {
    const checked = boxes.filter(b => b.checked);
    tbody.innerHTML = checked
      .map(b => `<tr><td></td><td><strong>${b.getAttribute('accountlabel')}</strong></td><td></td><td></td></tr>`)
      .join('');
    form.querySelector("input[name='approvalData']")?.remove();
    const input = document.createElement('input');
    input.type  = 'hidden';
    input.name  = 'approvalData';
    input.value = checked.map(b => {
      const ref = document.querySelector(`[accountrefid='${b.id}']`);
      return ref.getAttribute('accountreftype') + '|' + ref.getAttribute('accountref');
    }).join(',');
    form.appendChild(input);
    console.log('approvalData =', input.value);
  });
})();
```
