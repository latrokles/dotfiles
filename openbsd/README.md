# OpenBSD

Some more specific OpenBSD configurations

## power management

```
rcctl enable apmd
rcctl set apmd flags -A
rcctl start apmd
```

### lock screen when laptop suspends

- set up directory `doas mkdir /etc/apm`
- copy the script in `./etc/apm/suspend` 
- make it executable `chmod +x /etc/apm/suspend`


## video acceleration for Thinkpad T480

I have a a UHD 620 `dmesg | grep UHD`
```
pkg_add intel-vaapi-driver

```

## reference

- [openbsd dotfiles](https://gitlab.com/Zaney/openbsd)

