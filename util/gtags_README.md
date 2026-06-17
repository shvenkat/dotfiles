# GNU global/gtags

## Installation

Known working versions:
- GNU global: 6.6.11 or 6.6.14
- universal-ctags: 5.9.0 or 6.1.0
- pygments: 2.17.2 or 2.18.0

On macOS, install GNU global using homebrew, which bundles Python pygments, and
installs ctags as a dependency:

    brew install global

On Ubuntu, install with:

    sudo apt install global universal-ctags python3-pygments


## Configuration

Specify the path to the ctags program in ~/.globalrc:

    cat /etc/gtags/gtags.conf \
    | sed -e 's#:ctagscom=.*:\\$#:ctagscom=/usr/bin/ctags:\\#' \
    > ~/.globalrc

Set the environment variable GTAGSLABEL=pygments, which uses ctags to parse
definitions and pygments to parse references.


## Troubleshooting

Usually, Emacs with the ggtags package can keep the tag database files up to
date when a modified file is saved. If this automatic update fails and the
expected definition or references are not found, simply rebuild the tag
databases using `gtags`.

To test global/gtags and its database:

1.  Check that the GTAGSLABEL environment label is set. Simply passing
    --gtagslabel is not enough, as this value is not always propagated to
    children.

        echo $GTAGSLABEL

2.  Check which ctags program being used. Set it in `~/.globalrc` and ensure
    that it is installed.

        gtags --config=ctagscom

3.  Check that definitions and references are correctly identified in your
    Python source. You should see lines starting with D for definitions and R
    for references. If the definitions are missing, ctags is not being used
    (step 2).

        echo 'mypkg/mymodule.py' \
        | [GTAGSCONF=...] /usr/share/global/gtags/script/pygments_parser.py \
            --langmap='Python:.py'

    This will use the system version of the Python pygments package. To test a
    different version, you may need to set `PYTHONPATH` or use a virtualenv.

4.  Older versions of global/gtags emit errors about "SyntaxWarning" caused by
    regex strings not being marked with the "r" (raw) prefix. These warnings are
    harmless. You can apply the patch `gtags.patch` or upgrade to a recent
    version.
