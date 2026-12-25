[![MELPA](https://melpa.org/packages/auto-sudoedit-badge.svg)](https://melpa.org/#/auto-sudoedit)

auto-sudoedit

# English

## Summary

A package that automatically reopens files with sudo.

When opening a file that requires root authority,
you can open the file via sudo using tramp,
but it is troublesome to input it one by one.

This is a package that will automatically reopen with sudo if it cannot write to the opened file or directory.

## How to install

Place it in melpa or directly downloaded by PATH.

If downloaded directly

```el
(require 'auto-sudoedit)
```

auto-sudoedit works when minor mode is enabled.

```el
(auto-sudoedit-mode 1)
```

If you enable minor mode,
When you open a file that requires root privileges,
It will be reopened automatically.

## Remote files

A file opened via tramp (e.g. `/ssh:host:/etc/hosts`) is reopened with sudo on that host,
through a multi-hop such as `/ssh:host|sudo:root@host:/etc/hosts`.

- The methods that copy files out-of-band over ssh (e.g. `scp`, `rsync`), `sftp` and `sshfs` become `ssh` in the hop,
  because a hop only logs in to the host, and they log in with ssh.
- The user, the domain and the port of the original name are kept in the hop.

Since Emacs 29.2, tramp omits the hop from the file name by default.
The buffer is then named `/sudo:root@host:/etc/hosts`,
and tramp remembers the hop only until Emacs exits.
Such a name in recentf or in a bookmark doesn't open in a later session.
If you want them to work, set one of the following options of tramp.

```elisp
;; Write the hop in the file name.
(setq tramp-show-ad-hoc-proxies t)
;; Or save the hop that tramp remembers.
(setq tramp-save-ad-hoc-proxies t)
```

## Recommend

If you find the following message depressing

```
Autosave file on local temporary directory, do you want to continue? (y or n) y
```

On a non-shared PC, you can allow some security risk and use.
Set `tramp-allow-unsafe-temporary-files` to `t`.

# Japanese

## 概要

自動的にsudoでファイルを開き直すパッケージです。

root権限が必要なファイルを開く場合。
trampを使ってsudo経由でファイルを開くことが出来ますが、
一々入力するのは面倒くさいです。

これは開いたファイルかディレクトリに書き込みができない場合、
自動的にsudoで開き直してくれるパッケージです。

## How to install

melpaか直接ダウンロードでPATHが通った場所に置きます。

直接ダウンロードした場合は、

```el
(require 'auto-sudoedit)
```

auto-sudoeditはマイナーモードが有効の時に動きます。

```el
(auto-sudoedit-mode 1)
```

マイナーモードを有効にしておけば、
root権限が必要なファイルを開いたときに、
自動で開き直されます。

## リモートのファイル

tramp経由で開いたファイル(例: `/ssh:host:/etc/hosts`)は、
そのホストの上のsudoで開き直されます。
`/ssh:host|sudo:root@host:/etc/hosts`のようなマルチホップを通ります。

- sshの上で帯域外にファイルをコピーするメソッド(`scp`や`rsync`など)と`sftp`と`sshfs`は、
  ホップでは`ssh`になります。
  ホップはホストにログインするだけで、これらのメソッドはsshでログインするからです。
- 元の名前のユーザとドメインとポートはホップに残ります。

Emacs 29.2以降のtrampは、既定ではファイル名からホップを省きます。
バッファの名前は`/sudo:root@host:/etc/hosts`になり、
ホップはEmacsを終了するまでしかtrampに覚えられません。
recentfやブックマークに残ったこの名前は、後のセッションでは開けません。
開けるようにしたい場合は、trampの以下のオプションのどちらかを設定してください。

```elisp
;; ホップをファイル名に書きます。
(setq tramp-show-ad-hoc-proxies t)
;; または、trampが覚えたホップを保存します。
(setq tramp-save-ad-hoc-proxies t)
```

## 推奨

もし以下のメッセージが鬱陶しいならば、

```
Autosave file on local temporary directory, do you want to continue? (y or n) y
```

共有してないPCでは多少のセキュリティリスクを許容して、
`tramp-allow-unsafe-temporary-files`
を`t`にするのをオススメします。
