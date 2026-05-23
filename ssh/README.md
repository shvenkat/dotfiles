## Confirming each use of an SSH key

SSH keys should be encrypted on persistent storage. To avoid having to enter a
decryption passphrase for each use, keys can be decrypted once and stored in
memory by `ssh-agent`. To prevent unauthorized use by programs running locally,
or remotely if the agent forwarding is used, `ssh-agent` can be instructed to
confirm each use of a key.

    DISPLAY=ssh-askpass SSH_ASKPASS="$(which ssh-askpass)" ssh-agent-connect --start
    ssh-add -c KEY-PATH
