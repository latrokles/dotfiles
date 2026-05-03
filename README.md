# dotfiles


## installation

```
git clone https://github.com/latrokles/dotfiles ~/src/latrokles
ln -s ~/src/latrokles/dotfiles ~/dotfiles
```

### freebsd

```
# install packages
sudo pkg install -y $(cat ~/dotfiles/config/freebsd/pkgs)

# install configs
~/dotfiles/bin/unix/__manage.sh --install
```
