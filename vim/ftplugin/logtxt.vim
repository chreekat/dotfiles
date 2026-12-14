vim9script

# Script-wide var to prevent multiple invocations stepping on each other.
var buildJob: job

def ExecTimestamper(): list<string>
    const res = systemlist('cd ~/.vim; cabal exec -v0 log-timestamp', join(getline(1, '$'), "\n"))
    if v:shell_error != 0
        return []
    endif
    return res
enddef

def MkTimestamp(): list<string>
    const res = ExecTimestamper()
    if len(res) == 0
        # Have to rebuild first
        silent system('cd ~/.vim; cabal build log-timestamp')
        return ExecTimestamper()
    else
        # Refresh the binary in the background
        if job_status(buildJob) != 'run'
            buildJob = job_start(['cabal', 'build', '-v0', 'log-timestamp'], {
                cwd: expand('~/.vim'),
                exit_cb: (_, status) => {
                    if status != 0
                        echomsg 'log-timestamp: background cabal build failed'
                    endif
                },
            })
        endif
        return res
    endif
enddef

def Timestamp()
    # Clear blank lines at end of file
    :%s/\n\+\%$//e
    call append(line('$'), MkTimestamp())
    normal G
    startinsert!
enddef

def FoldLevel(lnum: number): string
    var line = getline(lnum)
    if line =~ '^# Week'
        return ">1"
    elseif line =~ '^\d\d\d\d-\d\d-\d\d'
        return ">2"
    else
        return "="
    endif
enddef

# If the current line has the string "billed", do nothing. Otherwise, append ";
# s:unbilled" to the line and enter insert mode in front of the ";".
def AddUnbilled()
    if getline('.') =~ 'billed'
        return
    endif
    normal $a ; s:unbilled
    normal F;
    startinsert
enddef

# Vim9 functions are script-level by default. Mappings execute outside the
# script context. But commands defined inside the script context are apparently
# munged to point inside the script context. So, great?
command -buffer FoldLevel echo FoldLevel(line('.'))
command -buffer Timestamp call Timestamp()
command -buffer AddUnbilled call AddUnbilled()

nnoremap <buffer> <F9> :Timestamp<cr>
nnoremap <buffer> <F10> :AddUnbilled<cr>
imap <buffer> <F10> <esc><F10>
setl sw=7 tw=90 fo-=a2 nowrap omnifunc=hledger#CompleteAccount
setl foldexpr=FoldLevel(v:lnum) foldmethod=expr fdc=3 fdl=2

b:undo_ftplugin = getbufvar(bufnr(), 'undo_ftplugin') .. '|setl sw< tw< fo< wrap< omnifunc< fde< fdm< fdc< fdl<'
