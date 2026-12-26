#!/usr/bin/env python3
"""General PTY terminal-emulator test harness and end-to-end TUI test suite for ATC.

Runs the same interactive terminal scenarios against both the Scala Native terminal client
(`atc-tui-*`) and the in-JVM terminal client (`atc.jar`) inside a real OS pseudo-terminal
(PTY) backed by a 2D VT100/ANSI screen emulator. Zero third-party dependencies (Python 3
standard library only); works on Linux and macOS.

Usage:
  python3 tests/tui_pty_test.py --mode both
  python3 tests/tui_pty_test.py --mode native --native-bin out/distTui.dest/atc-tui-linux-x86_64
  python3 tests/tui_pty_test.py --mode jvm --filter resize -v
"""

from __future__ import annotations

import argparse
import codecs
import errno
import fcntl
import glob
import json
import os
import pty
import re
import select
import shutil
import signal
import struct
import subprocess
import sys
import tempfile
import termios
import time
import unicodedata
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Optional


# ── 2D VT100 / ANSI Screen Emulator ──────────────────────────────────────────

def char_width(ch: str) -> int:
    code = ord(ch)
    if code < 32 or code == 0x7F:
        return 0
    if unicodedata.category(ch) in ("Mn", "Me", "Cf"):
        return 0
    if unicodedata.east_asian_width(ch) in ("W", "F"):
        return 2
    return 1


class _Row:
    __slots__ = ("cells", "wrapped")

    def __init__(self, cols: int, wrapped: bool = False) -> None:
        # "" = unwritten, str = character, None = trailing cell of a 2-column wide char
        self.cells: list[Optional[str]] = [""] * cols
        self.wrapped: bool = wrapped

    def clear_all(self) -> None:
        self.cells = [""] * len(self.cells)
        self.wrapped = False

    def clear_range(self, start: int, end: int) -> None:
        n = len(self.cells)
        lo = max(0, min(start, n))
        hi = max(lo, min(end, n))
        if 0 < lo < n and self.cells[lo] is None:
            self.cells[lo - 1] = ""
        for i in range(lo, hi):
            self.cells[i] = ""
        if hi < n and self.cells[hi] is None:
            self.cells[hi] = ""
        if hi >= n:
            self.wrapped = False

    def used_length(self) -> int:
        end = len(self.cells)
        while end > 0 and self.cells[end - 1] in ("", " "):
            end -= 1
        return end

    def text(self) -> str:
        end = self.used_length()
        out: list[str] = []
        for i in range(end):
            cell = self.cells[i]
            if cell == "":
                out.append(" ")
            elif cell is not None:
                out.append(cell)
        return "".join(out)


class ScreenEmulator:
    """2D VT100/ANSI terminal screen emulator supporting scroll regions, DECSC/DECRC,
    synchronized updates (?2026), bracketed paste (?2004), focus reporting (?1004),
    cursor visibility (?25), OSC titles/status, wide chars, and reflowing resize."""

    def __init__(self, cols: int = 80, rows: int = 24, reflows: bool = True) -> None:
        self.cols = max(1, cols)
        self.rows = max(1, rows)
        self.reflows = reflows
        self.grid: list[_Row] = [_Row(self.cols) for _ in range(self.rows)]
        self.scrollback: list[_Row] = []
        self.cur_row = 0
        self.cur_col = 0
        self.wrap_pending = False
        self.saved_row = 0
        self.saved_col = 0
        self.saved_wrap = False
        self.scroll_top = 0
        self.scroll_bottom = self.rows - 1

        self.cursor_visible = True
        self.bracketed_paste = False
        self.focus_reporting = False
        self._sync_depth = 0
        self.sync_count = 0
        self.sync_unbalanced = False
        self.bell_count = 0
        self.titles: list[str] = []
        self.program_statuses: list[str] = []

        self._decoder = codecs.getincrementaldecoder("utf-8")(errors="replace")
        self._state = "ground"
        self._seq: list[str] = []
        self._raw_chunks: list[str] = []

    @property
    def cursor(self) -> tuple[int, int]:
        return (self.cur_row, self.cur_col)

    @property
    def scroll_region(self) -> tuple[int, int]:
        return (self.scroll_top + 1, self.scroll_bottom + 1)

    @property
    def sync_balanced(self) -> bool:
        return self._sync_depth == 0 and not self.sync_unbalanced

    @property
    def screen_rows(self) -> list[str]:
        return [r.text() for r in self.grid]

    def row(self, idx: int) -> str:
        return self.grid[idx].text()

    @property
    def bottom_row(self) -> str:
        return self.grid[self.rows - 1].text()

    @property
    def scrollback_rows(self) -> list[str]:
        return [r.text() for r in self.scrollback]

    @property
    def all_lines(self) -> list[str]:
        vis = [r.text() for r in self.grid]
        while vis and vis[-1] == "":
            vis.pop()
        return [r.text() for r in self.scrollback] + vis

    @property
    def raw_output(self) -> str:
        return "".join(self._raw_chunks)

    def render_screen(self) -> str:
        lines = [f"{i:2d}|{r.text()}" for i, r in enumerate(self.grid)]
        meta = (
            f"size={self.cols}x{self.rows} cursor={self.cursor} region={self.scroll_region} "
            f"cursorVisible={self.cursor_visible} paste={self.bracketed_paste} syncBalanced={self.sync_balanced}"
        )
        return meta + "\n" + "\n".join(lines)

    def feed_bytes(self, data: bytes) -> None:
        if not data:
            return
        text = self._decoder.decode(data)
        self.feed(text)

    def feed(self, text: str) -> None:
        if not text:
            return
        self._raw_chunks.append(text)
        for ch in text:
            self._process(ch)

    def resize(self, new_cols: int, new_rows: int) -> None:
        target_cols = max(1, new_cols)
        target_rows = max(1, new_rows)
        was_full = self.scroll_top == 0 and self.scroll_bottom == self.rows - 1
        if self.reflows and target_cols != self.cols:
            self._reflow(target_cols, target_rows)
        else:
            self._clip(target_cols, target_rows)
        self.cols = target_cols
        self.rows = target_rows
        if was_full or self.scroll_bottom >= self.rows or self.scroll_top >= self.scroll_bottom:
            self.scroll_top = 0
            self.scroll_bottom = self.rows - 1
        self.saved_row = max(0, min(self.saved_row, self.rows - 1))
        self.saved_col = max(0, min(self.saved_col, self.cols - 1))
        self.wrap_pending = False

    def _clip(self, target_cols: int, target_rows: int) -> None:
        resized = []
        for r in self.grid:
            nr = _Row(target_cols)
            copy_n = min(len(r.cells), target_cols)
            nr.cells[:copy_n] = r.cells[:copy_n]
            if target_cols > 0 and nr.cells[target_cols - 1] not in ("", None):
                if char_width(nr.cells[target_cols - 1]) == 2:  # type: ignore[arg-type]
                    nr.cells[target_cols - 1] = ""
            resized.append(nr)
        if target_rows < self.rows:
            drop = max(0, self.cur_row - target_rows + 1)
            self.scrollback.extend(resized[:drop])
            self.grid = resized[drop : drop + target_rows]
            self.cur_row = max(0, min(self.cur_row - drop, target_rows - 1))
        elif target_rows > self.rows:
            pull = min(target_rows - self.rows, len(self.scrollback))
            pulled = []
            if pull > 0:
                for sr in self.scrollback[-pull:]:
                    nr = _Row(target_cols)
                    copy_n = min(len(sr.cells), target_cols)
                    nr.cells[:copy_n] = sr.cells[:copy_n]
                    pulled.append(nr)
                del self.scrollback[-pull:]
            extra = [_Row(target_cols) for _ in range(target_rows - self.rows - pull)]
            self.grid = pulled + resized + extra
            self.cur_row = min(self.cur_row + pull, target_rows - 1)
        else:
            self.grid = resized
        self.cur_col = max(0, min(self.cur_col, target_cols - 1))

    def _reflow(self, target_cols: int, target_rows: int) -> None:
        all_rows = self.scrollback + self.grid
        old_sb = len(self.scrollback)
        abs_cur_row = old_sb + self.cur_row
        last_used = abs_cur_row
        for idx in range(len(all_rows) - 1, abs_cur_row, -1):
            if all_rows[idx].used_length() > 0:
                last_used = idx
                break
        active = all_rows[: last_used + 1]

        new_rows: list[_Row] = []
        sb_new_count = 0
        new_cur_abs = 0
        new_cur_col = 0
        r = 0
        while r < len(active):
            if r == old_sb:
                sb_new_count = len(new_rows)
            logical: list[str] = []
            cur_offset = -1
            continuing = True
            while continuing and r < len(active):
                row = active[r]
                limit = len(row.cells) if row.wrapped else row.used_length()
                if r == abs_cur_row:
                    offset_in_row = sum(1 for c in range(min(self.cur_col, len(row.cells))) if row.cells[c] is not None)
                    cur_offset = len(logical) + offset_in_row
                for c in range(limit):
                    cell = row.cells[c]
                    if cell is not None:
                        logical.append(" " if cell == "" else cell)
                continuing = row.wrapped
                r += 1

            cur = _Row(target_cols)
            col = 0
            if cur_offset == 0 and not logical:
                new_cur_abs = len(new_rows)
                new_cur_col = 0
            for pos, ch in enumerate(logical):
                if pos == cur_offset:
                    new_cur_abs = len(new_rows)
                    new_cur_col = col
                w = max(1, char_width(ch))
                if col > 0 and col + w > target_cols:
                    cur.wrapped = True
                    new_rows.append(cur)
                    cur = _Row(target_cols)
                    col = 0
                if pos == cur_offset and col == 0 and new_cur_abs < len(new_rows):
                    new_cur_abs = len(new_rows)
                    new_cur_col = 0
                self._place(cur, col, ch, w, target_cols)
                col += w
            if cur_offset >= len(logical):
                new_cur_abs = len(new_rows)
                new_cur_col = min(col, target_cols - 1)
            new_rows.append(cur)

        min_vis = max(0, new_cur_abs - target_rows + 1)
        grow_pull = max(0, target_rows - self.rows)
        vis_start = min(len(new_rows), max(min_vis, max(0, sb_new_count - grow_pull)))
        self.scrollback = new_rows[:vis_start]
        visible = new_rows[vis_start : vis_start + target_rows]
        while len(visible) < target_rows:
            visible.append(_Row(target_cols))
        self.grid = visible
        self.cur_row = max(0, min(new_cur_abs - vis_start, target_rows - 1))
        self.cur_col = max(0, min(new_cur_col, target_cols - 1))

    @staticmethod
    def _place(row: _Row, col: int, ch: str, w: int, cols: int) -> None:
        if 0 <= col < cols:
            if row.cells[col] is None and col > 0:
                row.cells[col - 1] = ""
            if col + 1 < cols and row.cells[col + 1] is None:
                row.cells[col + 1] = ""
            row.cells[col] = ch
            if w == 2 and col + 1 < cols:
                if col + 2 < cols and row.cells[col + 2] is None:
                    row.cells[col + 2] = ""
                row.cells[col + 1] = None

    def _process(self, ch: str) -> None:
        code = ord(ch)
        if self._state == "ground":
            if code == 0x1B:
                self._state = "escape"
            elif ch == "\r":
                self.cur_col = 0
                self.wrap_pending = False
            elif ch == "\n":
                self.wrap_pending = False
                self._line_feed()
            elif ch == "\b":
                self.cur_col = max(0, self.cur_col - 1)
                self.wrap_pending = False
            elif ch == "\t":
                self.wrap_pending = False
                self.cur_col = min(self.cols - 1, ((self.cur_col // 8) + 1) * 8)
            elif code == 0x07:
                self.bell_count += 1
            elif code >= 32:
                self._put_printable(ch)
        elif self._state == "escape":
            if ch == "[":
                self._seq.clear()
                self._state = "csi"
            elif ch == "]":
                self._seq.clear()
                self._state = "osc"
            elif ch == "7":
                self.saved_row, self.saved_col, self.saved_wrap = self.cur_row, self.cur_col, self.wrap_pending
                self._state = "ground"
            elif ch == "8":
                self.cur_row = max(0, min(self.saved_row, self.rows - 1))
                self.cur_col = max(0, min(self.saved_col, self.cols - 1))
                self.wrap_pending = self.saved_wrap
                self._state = "ground"
            elif ch == "D":
                self.wrap_pending = False
                self._line_feed()
                self._state = "ground"
            elif ch == "M":
                self.wrap_pending = False
                self._reverse_index()
                self._state = "ground"
            else:
                self._state = "ground"
        elif self._state == "csi":
            if 0x40 <= code <= 0x7E:
                self._handle_csi("".join(self._seq), ch)
                self._state = "ground"
            elif 0x20 <= code <= 0x3F:
                self._seq.append(ch)
            else:
                self._state = "ground"
        elif self._state == "osc":
            if code == 0x07:
                self._handle_osc("".join(self._seq))
                self._state = "ground"
            elif code == 0x1B:
                self._state = "osc_esc"
            else:
                self._seq.append(ch)
        elif self._state == "osc_esc":
            if ch == "\\":
                self._handle_osc("".join(self._seq))
                self._state = "ground"
            else:
                self._state = "escape"
                self._process(ch)

    def _put_printable(self, ch: str) -> None:
        w = char_width(ch)
        if w <= 0:
            return
        if self.wrap_pending or (w == 2 and self.cur_col == self.cols - 1 and self.cols >= 2):
            self.grid[self.cur_row].wrapped = True
            self.cur_col = 0
            self.wrap_pending = False
            self._line_feed()
        self._place(self.grid[self.cur_row], self.cur_col, ch, w, self.cols)
        if self.cur_col + w >= self.cols:
            self.cur_col = self.cols - 1
            self.wrap_pending = True
        else:
            self.cur_col += w

    def _line_feed(self) -> None:
        if self.cur_row == self.scroll_bottom:
            self._scroll_up(self.scroll_top, self.scroll_bottom)
        elif self.cur_row < self.rows - 1:
            self.cur_row += 1

    def _reverse_index(self) -> None:
        if self.cur_row == self.scroll_top:
            self._scroll_down(self.scroll_top, self.scroll_bottom)
        elif self.cur_row > 0:
            self.cur_row -= 1

    def _scroll_up(self, top: int, bottom: int) -> None:
        if top == 0:
            self.scrollback.append(self.grid[0])
        for r in range(top, bottom):
            self.grid[r] = self.grid[r + 1]
        self.grid[bottom] = _Row(self.cols)

    def _scroll_down(self, top: int, bottom: int) -> None:
        for r in range(bottom, top, -1):
            self.grid[r] = self.grid[r - 1]
        self.grid[top] = _Row(self.cols)

    def _handle_csi(self, raw_params: str, final: str) -> None:
        is_private = raw_params.startswith("?")
        param_str = raw_params[1:] if is_private else raw_params
        params = [int(p) if p.isdigit() else 0 for p in param_str.split(";")] if param_str else []

        def p(idx: int, default: int) -> int:
            return params[idx] if idx < len(params) and params[idx] > 0 else default

        def p0(idx: int) -> int:
            return params[idx] if idx < len(params) else 0

        if is_private:
            if final in ("h", "l"):
                enabled = final == "h"
                for m in params:
                    if m == 25:
                        self.cursor_visible = enabled
                    elif m == 2004:
                        self.bracketed_paste = enabled
                    elif m == 1004:
                        self.focus_reporting = enabled
                    elif m == 2026:
                        if enabled:
                            self._sync_depth += 1
                            self.sync_count += 1
                        else:
                            self._sync_depth -= 1
                            if self._sync_depth < 0:
                                self.sync_unbalanced = True
            return

        if final == "A":
            min_r = self.scroll_top if self.cur_row >= self.scroll_top else 0
            self.cur_row = max(min_r, self.cur_row - p(0, 1))
            self.wrap_pending = False
        elif final == "B":
            max_r = self.scroll_bottom if self.cur_row <= self.scroll_bottom else self.rows - 1
            self.cur_row = min(max_r, self.cur_row + p(0, 1))
            self.wrap_pending = False
        elif final == "C":
            self.cur_col = min(self.cols - 1, self.cur_col + p(0, 1))
            self.wrap_pending = False
        elif final == "D":
            self.cur_col = max(0, self.cur_col - p(0, 1))
            self.wrap_pending = False
        elif final == "G":
            self.cur_col = max(0, min(self.cols - 1, p(0, 1) - 1))
            self.wrap_pending = False
        elif final in ("H", "f"):
            self.cur_row = max(0, min(self.rows - 1, p(0, 1) - 1))
            self.cur_col = max(0, min(self.cols - 1, p(1, 1) - 1))
            self.wrap_pending = False
        elif final == "K":
            self.wrap_pending = False
            mode = p0(0)
            if mode == 0:
                self.grid[self.cur_row].clear_range(self.cur_col, self.cols)
            elif mode == 1:
                self.grid[self.cur_row].clear_range(0, self.cur_col + 1)
            elif mode == 2:
                self.grid[self.cur_row].clear_all()
        elif final == "J":
            self.wrap_pending = False
            mode = p0(0)
            if mode == 0:
                self.grid[self.cur_row].clear_range(self.cur_col, self.cols)
                for r in range(self.cur_row + 1, self.rows):
                    self.grid[r].clear_all()
            elif mode == 1:
                for r in range(0, self.cur_row):
                    self.grid[r].clear_all()
                self.grid[self.cur_row].clear_range(0, self.cur_col + 1)
            elif mode == 2:
                for r in range(self.rows):
                    self.grid[r].clear_all()
            elif mode == 3:
                self.scrollback.clear()
        elif final == "r":
            top = max(0, min(self.rows - 1, p(0, 1) - 1))
            bot = max(0, min(self.rows - 1, p(1, self.rows) - 1))
            if top < bot:
                self.scroll_top, self.scroll_bottom = top, bot
            else:
                self.scroll_top, self.scroll_bottom = 0, self.rows - 1
            self.cur_row, self.cur_col, self.wrap_pending = 0, 0, False
        elif final == "s":
            self.saved_row, self.saved_col, self.saved_wrap = self.cur_row, self.cur_col, self.wrap_pending
        elif final == "u":
            self.cur_row = max(0, min(self.saved_row, self.rows - 1))
            self.cur_col = max(0, min(self.saved_col, self.cols - 1))
            self.wrap_pending = self.saved_wrap

    def _handle_osc(self, payload: str) -> None:
        if ";" not in payload:
            return
        code, body = payload.split(";", 1)
        if code in ("0", "2"):
            self.titles.append(body)
        elif code == "7501":
            self.program_statuses.append(body)


# ── Real OS PTY Session Controller ───────────────────────────────────────────

def _set_winsize(fd: int, cols: int, rows: int) -> None:
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0))


def _configure_cooked(fd: int) -> None:
    attrs = termios.tcgetattr(fd)
    attrs[0] |= termios.ICRNL
    attrs[1] |= termios.OPOST | termios.ONLCR
    attrs[3] |= termios.ICANON | termios.ECHO | termios.ISIG | termios.IEXTEN
    termios.tcsetattr(fd, termios.TCSANOW, attrs)


class PtySession:
    """Drives a real child process inside an OS PTY connected to a [[ScreenEmulator]].

    When `job_control=True`, spawns a POSIX session-leader supervisor so the target runs in
    a non-orphaned foreground process group (matching bash/zsh) where `SIGTSTP` (Ctrl-Z)
    genuinely stops the target and `SIGCONT` resumes it.
    """

    def __init__(
        self,
        cmd: list[str],
        cols: int = 96,
        rows: int = 28,
        env: Optional[dict[str, str]] = None,
        cwd: Optional[Path] = None,
        job_control: bool = False,
    ) -> None:
        self.cmd = cmd
        self.screen = ScreenEmulator(cols=cols, rows=rows, reflows=True)
        self.job_control = job_control
        self.master_fd, slave_fd = pty.openpty()
        self.slave_path = os.ttyname(slave_fd)
        _configure_cooked(slave_fd)
        _set_winsize(slave_fd, cols, rows)
        os.set_blocking(self.master_fd, False)

        self._proc: Optional[subprocess.Popen[bytes]] = None
        self._supervisor_pid: Optional[int] = None
        self._target_pid: Optional[int] = None
        self._ctrl_in: Optional[int] = None
        self._ctrl_out: Optional[int] = None
        self._exit_code: Optional[int] = None
        self._eof = False

        child_env = os.environ.copy()
        for var in ("NO_COLOR", "ATC_ASCII", "TMUX", "TMUX_PANE", "ATC_TUI", "ATC_DEBUG"):
            child_env.pop(var, None)
        if env:
            child_env.update(env)

        try:
            if job_control:
                self._start_with_job_control(slave_fd, child_env, cwd)
            else:
                def setup_ctty() -> None:
                    os.setsid()
                    fcntl.ioctl(0, termios.TIOCSCTTY, 0)

                self._proc = subprocess.Popen(
                    cmd,
                    stdin=slave_fd,
                    stdout=slave_fd,
                    stderr=slave_fd,
                    cwd=str(cwd) if cwd else None,
                    env=child_env,
                    preexec_fn=setup_ctty,
                    close_fds=True,
                )
                self._target_pid = self._proc.pid
        finally:
            os.close(slave_fd)

    def _start_with_job_control(self, slave_fd: int, env: dict[str, str], cwd: Optional[Path]) -> None:
        """Fork a POSIX session-leader supervisor + foreground child group for real Ctrl-Z."""
        p2s_r, p2s_w = os.pipe()
        s2p_r, s2p_w = os.pipe()
        sup_pid = os.fork()
        if sup_pid == 0:
            # Session-leader supervisor process.
            os.close(self.master_fd)
            os.close(p2s_w)
            os.close(s2p_r)
            try:
                os.setsid()
                fcntl.ioctl(slave_fd, termios.TIOCSCTTY, 0)
                for sig in (signal.SIGTTOU, signal.SIGTTIN, signal.SIGTSTP):
                    signal.signal(sig, signal.SIG_IGN)
                child_pid = os.fork()
                if child_pid == 0:
                    os.close(p2s_r)
                    os.close(s2p_w)
                    os.setpgid(0, 0)
                    for sig in (signal.SIGTTOU, signal.SIGTTIN, signal.SIGTSTP):
                        signal.signal(sig, signal.SIG_DFL)
                    os.dup2(slave_fd, 0)
                    os.dup2(slave_fd, 1)
                    os.dup2(slave_fd, 2)
                    if slave_fd > 2:
                        os.close(slave_fd)
                    if cwd:
                        os.chdir(str(cwd))
                    os.execvpe(self.cmd[0], self.cmd, env)
                    os._exit(127)
                try:
                    os.setpgid(child_pid, child_pid)
                except (ProcessLookupError, PermissionError):
                    pass
                os.tcsetpgrp(slave_fd, child_pid)
                os.close(slave_fd)
                os.write(s2p_w, f"PID:{child_pid}\n".encode())
                while True:
                    _, status = os.waitpid(child_pid, os.WUNTRACED)
                    if os.WIFSTOPPED(status):
                        os.write(s2p_w, f"STOPPED:{os.WSTOPSIG(status)}\n".encode())
                        cmd_bytes = os.read(p2s_r, 64)
                        if not cmd_bytes:
                            os.killpg(child_pid, signal.SIGKILL)
                            break
                        if b"CONT" in cmd_bytes:
                            os.killpg(child_pid, signal.SIGCONT)
                        elif b"KILL" in cmd_bytes:
                            os.killpg(child_pid, signal.SIGKILL)
                            break
                    else:
                        code = os.WEXITSTATUS(status) if os.WIFEXITED(status) else (128 + os.WTERMSIG(status))
                        os.write(s2p_w, f"EXIT:{code}\n".encode())
                        break
            except BaseException:
                os._exit(1)
            os._exit(0)
        os.close(p2s_r)
        os.close(s2p_w)
        self._supervisor_pid = sup_pid
        self._ctrl_out = p2s_w
        self._ctrl_in = s2p_r
        os.set_blocking(self._ctrl_in, False)
        line = self._read_ctrl_line(timeout=10.0)
        if not line.startswith("PID:"):
            raise AssertionError(f"supervisor failed to start target: {line!r}")
        self._target_pid = int(line.split(":", 1)[1])

    def _read_ctrl_line(self, timeout: float = 10.0) -> str:
        assert self._ctrl_in is not None
        deadline = time.monotonic() + timeout
        buf = bytearray()
        while time.monotonic() < deadline:
            self.drain(0.02)
            r, _, _ = select.select([self._ctrl_in], [], [], 0.05)
            if r:
                chunk = os.read(self._ctrl_in, 256)
                if not chunk:
                    break
                buf.extend(chunk)
                if b"\n" in buf:
                    return buf.decode("utf-8", "replace").strip()
        raise AssertionError(
            f"timed out waiting for job-control event (got {buf!r})\n{self.screen.render_screen()}"
        )

    def __enter__(self) -> PtySession:
        return self

    def __exit__(self, *_: object) -> None:
        self.close()

    def drain(self, timeout: float = 0.0) -> None:
        if self._eof:
            return
        deadline = time.monotonic() + timeout
        while True:
            wait = max(0.0, deadline - time.monotonic())
            r, _, _ = select.select([self.master_fd], [], [], wait)
            if not r:
                break
            try:
                chunk = os.read(self.master_fd, 8192)
            except OSError as exc:
                if exc.errno in (errno.EIO, errno.EBADF):
                    self._eof = True
                    break
                if exc.errno in (errno.EAGAIN, errno.EWOULDBLOCK):
                    break
                raise
            if not chunk:
                self._eof = True
                break
            self.screen.feed_bytes(chunk)
            deadline = time.monotonic()

    def send(self, text: str) -> None:
        data = text.encode("utf-8")
        view = memoryview(data)
        while view:
            _, w, _ = select.select([], [self.master_fd], [], 5.0)
            if not w:
                raise AssertionError("PTY master not writable")
            n = os.write(self.master_fd, view)
            view = view[n:]

    def resize(self, cols: int, rows: int) -> None:
        self.drain(0.02)
        self.screen.resize(cols, rows)
        _set_winsize(self.master_fd, cols, rows)

    def send_signal(self, sig: int) -> None:
        assert self._target_pid is not None
        os.kill(self._target_pid, sig)

    def wait_stopped(self, timeout: float = 10.0) -> int:
        assert self.job_control
        line = self._read_ctrl_line(timeout=timeout)
        if not line.startswith("STOPPED:"):
            raise AssertionError(f"expected STOPPED from supervisor, got {line!r}\n{self.screen.render_screen()}")
        self.drain(0.05)
        return int(line.split(":", 1)[1])

    def resume_stopped(self) -> None:
        assert self._ctrl_out is not None
        os.write(self._ctrl_out, b"CONT\n")

    def termios_lflag(self) -> int:
        try:
            return termios.tcgetattr(self.master_fd)[3]
        except termios.error:
            # BSD/macOS PTYs require inspecting the slave node directly.
            fd = os.open(self.slave_path, os.O_RDONLY | os.O_NOCTTY | os.O_NONBLOCK)
            try:
                return termios.tcgetattr(fd)[3]
            finally:
                os.close(fd)

    def is_raw_mode(self) -> bool:
        lflag = self.termios_lflag()
        return (lflag & termios.ICANON) == 0 and (lflag & termios.ECHO) == 0

    def is_cooked_mode(self) -> bool:
        lflag = self.termios_lflag()
        return (lflag & termios.ICANON) != 0 and (lflag & termios.ECHO) != 0

    def wait_for(self, desc: str, pred: Callable[[], bool], timeout: float = 30.0) -> None:
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            self.drain(0.05)
            if pred():
                return
            if self._proc is not None and self._proc.poll() is not None:
                self.drain(0.05)
                if pred():
                    return
                raise AssertionError(
                    f"process exited early (code={self._proc.returncode}) while waiting for {desc}\n"
                    f"{self.screen.render_screen()}\nRecent all_lines:\n"
                    + "\n".join(self.screen.all_lines[-25:])
                )
        raise AssertionError(
            f"timed out after {timeout:.1f}s waiting for {desc}\n"
            f"{self.screen.render_screen()}\nRecent all_lines:\n"
            + "\n".join(self.screen.all_lines[-25:])
        )

    def wait_exit(self, timeout: float = 20.0) -> int:
        if self._exit_code is not None:
            return self._exit_code
        deadline = time.monotonic() + timeout
        if self.job_control:
            line = self._read_ctrl_line(timeout=timeout)
            if not line.startswith("EXIT:"):
                raise AssertionError(f"expected EXIT from supervisor, got {line!r}")
            self._exit_code = int(line.split(":", 1)[1])
            self.drain(0.1)
            return self._exit_code

        assert self._proc is not None
        while time.monotonic() < deadline:
            self.drain(0.05)
            rc = self._proc.poll()
            if rc is not None:
                self.drain(0.1)
                self._exit_code = (128 - rc) if rc < 0 else rc
                return self._exit_code
        raise AssertionError(
            f"timed out after {timeout:.1f}s waiting for exit\n{self.screen.render_screen()}"
        )

    def close(self) -> None:
        if self._proc is not None and self._proc.poll() is None:
            try:
                os.killpg(self._proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            try:
                self._proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                pass
        if self._supervisor_pid is not None:
            if self._ctrl_out is not None:
                try:
                    os.write(self._ctrl_out, b"KILL\n")
                except OSError:
                    pass
            try:
                os.kill(self._supervisor_pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            try:
                os.waitpid(self._supervisor_pid, 0)
            except ChildProcessError:
                pass
            self._supervisor_pid = None
        for fd in (self._ctrl_in, self._ctrl_out, self.master_fd):
            if fd is not None:
                try:
                    os.close(fd)
                except OSError:
                    pass
        self._ctrl_in = None
        self._ctrl_out = None


# ── Targets (JVM and Scala Native) ───────────────────────────────────────────

@dataclass(frozen=True)
class Target:
    name: str  # "jvm" or "native"
    java: str
    jar: Path
    lib_jar: Path
    native_bin: Optional[Path] = None

    def command(self, ws: Workspace, atc_args: list[str]) -> list[str]:
        server_cmd = [
            self.java,
            f"-Duser.home={ws.home}",
            f"-Djava.io.tmpdir={ws.tmp}",
            f"-Datc.lib.classpath={self.lib_jar}",
            "-jar",
            str(self.jar),
        ]
        if self.name == "native":
            assert self.native_bin is not None
            return [str(self.native_bin), *server_cmd, "--", *atc_args]
        return [*server_cmd, *atc_args]


@dataclass
class Workspace:
    root: Path
    home: Path
    project: Path
    tmp: Path
    config_file: Path

    def env(self) -> dict[str, str]:
        return {
            "HOME": str(self.home),
            "TMPDIR": str(self.tmp),
            "TERM": "xterm-256color",
            "LANG": "en_US.UTF-8",
            "LC_CTYPE": "en_US.UTF-8",
            "ATC_CHECK_UPDATES": "0",
            "NO_COLOR": "",
        }

    def clean_env(self) -> dict[str, str]:
        env = self.env()
        env.pop("NO_COLOR", None)
        return env


def make_workspace(prefix: str = "atc-pty-") -> Workspace:
    root = Path(tempfile.mkdtemp(prefix=prefix)).resolve()
    home = root / "home"
    project = root / "project"
    tmp = root / "tmp"
    (home / ".atc").mkdir(parents=True)
    (project / ".atc").mkdir(parents=True)
    tmp.mkdir(parents=True)
    # Empty project config suppresses the starter-config wizard while keeping writes ungranted.
    (project / ".atc" / "config.json").write_text("{}\n", encoding="utf-8")
    cfg = home / ".atc" / "config.json"
    cfg.write_text(
        json.dumps(
            {
                "providers": {"echo": {"api": "echo", "models": {"echo": {}}}},
                "model": "echo",
                "predictInput": False,
                "notifications": "off",
            }
        )
        + "\n",
        encoding="utf-8",
    )
    return Workspace(root=root, home=home, project=project, tmp=tmp, config_file=cfg)


# ── Scenario Registry & Tests ────────────────────────────────────────────────

SCENARIOS: list[tuple[str, tuple[str, ...], Callable[[Target, Workspace], None]]] = []


def scenario(name: str, modes: tuple[str, ...] = ("jvm", "native")):
    def wrap(fn: Callable[[Target, Workspace], None]):
        SCENARIOS.append((name, modes, fn))
        return fn

    return wrap


def _assert(cond: bool, msg: str) -> None:
    if not cond:
        raise AssertionError(msg)


def _at_prompt(screen: ScreenEmulator) -> bool:
    return "echo" in screen.bottom_row and screen.row(screen.cursor[0]).startswith(">")


@scenario("interactive_session", modes=("jvm", "native"))
def test_interactive_session(target: Target, ws: Workspace) -> None:
    cmd = target.command(ws, ["-C", str(ws.project)])
    env = ws.clean_env()
    with PtySession(cmd, cols=96, rows=28, env=env, cwd=ws.project) as sess:
        s = sess.screen

        # 1. Startup: raw mode entered, banner drawn, prompt visible, footer pinned on bottom row.
        sess.wait_for(
            "startup banner, prompt, and footer",
            lambda: any("ATC " in line for line in s.all_lines) and _at_prompt(s),
            timeout=45.0,
        )
        _assert(sess.is_raw_mode(), "expected raw mode (ICANON=0, ECHO=0) during interactive session")
        _assert(s.bracketed_paste, "expected bracketed paste (?2004h) enabled")
        _assert(s.scroll_region == (1, 27), f"expected scroll region (1, 27), got {s.scroll_region}")

        # 2. REPL execution + persistent state across turns.
        sess.send("run: 1 + 1\r")
        sess.wait_for(
            "first REPL result (res0 = 2)",
            lambda: any("val res0: Int = 2" in l for l in s.all_lines)
            and sum("finished in" in l for l in s.all_lines) >= 1
            and _at_prompt(s),
        )
        _assert("echo" in s.bottom_row, f"footer drifted after turn 1:\n{s.render_screen()}")

        sess.send("run: res0 * 21\r")
        sess.wait_for(
            "second REPL result (res1 = 42)",
            lambda: any("val res1: Int = 42" in l for l in s.all_lines)
            and sum("finished in" in l for l in s.all_lines) >= 2
            and _at_prompt(s),
        )

        # 3. Local TUI commands and server menu navigation.
        sess.send("/output 1\r")
        sess.wait_for("/output 1", lambda: any("/output 1" in l for l in s.all_lines) and _at_prompt(s))
        sess.send("/help\r")
        sess.wait_for("/help shortcuts", lambda: any("Shortcuts:" in l for l in s.all_lines) and _at_prompt(s))
        sess.send("/cost\r")
        sess.wait_for("/cost view", lambda: any("Usage & Context" in l for l in s.all_lines) and _at_prompt(s))
        sess.send("/perms\r")
        sess.wait_for("/perms view", lambda: any("Permissions" in l for l in s.all_lines) and _at_prompt(s))

        sess.send("/model\r")
        sess.wait_for(
            "/model menu",
            lambda: any("Choose the model" in r for r in s.screen_rows) and "Arrows move" in s.bottom_row,
        )
        sess.send("\x1b")  # Esc cancels menu
        sess.wait_for(
            "prompt after /model cancel",
            lambda: not any("Choose the model" in r for r in s.screen_rows) and _at_prompt(s),
        )

        # 4. Agent AskRequest interactive popup.
        sess.send('run: ask("Pick color?", List("red", "blue"))\r')
        sess.wait_for(
            "ask popup",
            lambda: any("Pick color?" in r for r in s.screen_rows)
            and any("blue" in r for r in s.screen_rows)
            and "Arrows move" in s.bottom_row,
        )
        # Wait past ListMenu's 300ms EnterDelayNanos guard before sending hotkey '2'.
        time.sleep(0.35)
        sess.send("2")
        sess.wait_for(
            "ask answer returned",
            lambda: sum("finished in" in l for l in s.all_lines) >= 3
            and any("blue" in l for l in s.all_lines[-10:])
            and _at_prompt(s),
        )

        # 5. Permission prompt + live PTY narrow/shrink resize (TIOCSWINSZ / SIGWINCH).
        sess.send('run: requestFiles("blocked.txt", Access.Write, "save file") { write("blocked.txt", "nope") }\r')
        sess.wait_for(
            "permission prompt",
            lambda: any("Permission request" in r for r in s.screen_rows)
            and any("Always allow in this project" in r for r in s.screen_rows)
            and "Arrows move" in s.bottom_row,
        )
        sess.resize(42, 20)
        sess.wait_for(
            "narrowed permission menu redrawn cleanly",
            lambda: s.rows == 20
            and s.scroll_region == (1, 19)
            and "Arrows move" in s.bottom_row
            and any("3. Always allow" in r and r.endswith("…") for r in s.screen_rows),
        )
        deny_rows = [i for i, r in enumerate(s.screen_rows) if "4. Deny" in r]
        revise_rows = [i for i, r in enumerate(s.screen_rows) if "5. Tell the agent" in r]
        _assert(len(deny_rows) == 1, f"expected exactly 1 Deny row after narrow:\n{s.render_screen()}")
        _assert(len(revise_rows) == 1, f"expected exactly 1 Revise row after narrow:\n{s.render_screen()}")
        after_menu = s.screen_rows[revise_rows[0] + 1 : 19]
        _assert(
            all(row == "" for row in after_menu),
            f"stale rows remained below narrowed permission menu:\n{s.render_screen()}",
        )

        # Resize wider again and deny with Esc.
        sess.resize(90, 26)
        sess.wait_for("resized wider", lambda: s.rows == 26 and s.scroll_region == (1, 25))
        sess.send("\x1b")
        sess.wait_for(
            "permission denied turn finished",
            lambda: sum("finished in" in l for l in s.all_lines) >= 4 and _at_prompt(s),
        )
        _assert(not (ws.project / "blocked.txt").exists(), "denied write must not create blocked.txt")

        # 6. Ctrl-L clears viewport while preserving scrollback and pinning the footer.
        scrollback_before = len(s.scrollback_rows)
        sess.send("draft\x0c")
        sess.wait_for(
            "Ctrl-L redraw",
            lambda: s.row(0).startswith("> draft") and "echo" in s.bottom_row,
        )
        _assert(len(s.scrollback_rows) >= scrollback_before, "Ctrl-L must preserve scrollback")
        sess.send("\x15")  # Ctrl-U clears the draft line

        # 7. Mid-turn Ctrl-C cancels a running REPL loop and keeps the session usable.
        # Split the literal so the echoed prompt line does not match before the loop executes.
        sess.send('run: { println("LOOP_" + "READY"); while true do () }\r')
        sess.wait_for(
            "REPL loop running (LOOP_READY printed)",
            lambda: any("LOOP_READY" in r for r in s.screen_rows),
        )
        sess.send("\x03")
        sess.wait_for(
            "interrupted turn returned to prompt",
            lambda: any("interrupted in" in r for r in s.screen_rows) and _at_prompt(s),
        )
        sess.send("run: 7 * 9\r")
        sess.wait_for(
            "post-interrupt REPL healthy",
            lambda: any("= 63" in r for r in s.screen_rows)
            and any("finished in" in r for r in s.screen_rows)
            and _at_prompt(s),
        )

        # 8. Ctrl-D graceful exit restores cooked termios and terminal modes.
        sess.send("\x04")
        code = sess.wait_exit(timeout=20.0)
        _assert(code == 0, f"expected exit 0 on Ctrl-D, got {code}")
        _assert(s.cursor_visible, "cursor must be visible after exit")
        _assert(not s.bracketed_paste, "bracketed paste (?2004l) must be disabled on exit")
        _assert(s.sync_balanced, "synchronized output (?2026h/l) must be balanced")
        _assert(sess.is_cooked_mode(), "cooked termios (ICANON|ECHO) must be restored on exit")


@scenario("sigterm_restores_terminal", modes=("jvm", "native"))
def test_sigterm_restores_terminal(target: Target, ws: Workspace) -> None:
    cmd = target.command(ws, ["-C", str(ws.project)])
    with PtySession(cmd, cols=84, rows=24, env=ws.clean_env(), cwd=ws.project) as sess:
        s = sess.screen
        sess.wait_for(
            "ready prompt in raw mode",
            lambda: _at_prompt(s) and sess.is_raw_mode(),
            timeout=45.0,
        )
        sess.send_signal(signal.SIGTERM)
        code = sess.wait_exit(timeout=20.0)
        expected = {128 + signal.SIGTERM} if target.name == "native" else {0, 128 + signal.SIGTERM}
        _assert(code in expected, f"unexpected SIGTERM exit code for {target.name}: {code} (expected {expected})")
        _assert(s.cursor_visible, "cursor must be restored on SIGTERM")
        _assert(not s.bracketed_paste, "bracketed paste must be disabled on SIGTERM")
        _assert(sess.is_cooked_mode(), "cooked termios must be restored on SIGTERM")


@scenario("sigtstp_suspend_and_resume", modes=("native",))
def test_sigtstp_suspend_and_resume(target: Target, ws: Workspace) -> None:
    cmd = target.command(ws, ["-C", str(ws.project)])
    with PtySession(cmd, cols=84, rows=24, env=ws.clean_env(), cwd=ws.project, job_control=True) as sess:
        s = sess.screen
        sess.wait_for(
            "ready prompt in raw mode",
            lambda: _at_prompt(s) and sess.is_raw_mode(),
            timeout=45.0,
        )
        # Press Ctrl-Z to suspend via SIGTSTP.
        sess.send("\x1a")
        stop_sig = sess.wait_stopped(timeout=10.0)
        _assert(stop_sig == signal.SIGTSTP, f"expected SIGTSTP ({signal.SIGTSTP}), got {stop_sig}")
        _assert(sess.is_cooked_mode(), "cooked termios must be restored while suspended")
        _assert(s.scroll_region == (1, 24), f"scroll region must be released while suspended, got {s.scroll_region}")
        _assert(not s.bracketed_paste, "bracketed paste must be disabled while suspended")

        # Resume via SIGCONT and verify raw mode, footer, and REPL usability.
        sess.resume_stopped()
        sess.wait_for(
            "resumed in raw mode with pinned footer",
            lambda: sess.is_raw_mode()
            and s.bracketed_paste
            and s.scroll_region == (1, 23)
            and _at_prompt(s),
            timeout=15.0,
        )
        sess.send("run: 2 + 3\r")
        sess.wait_for(
            "REPL turn after resume",
            lambda: any("val res0: Int = 5" in l for l in s.all_lines) and _at_prompt(s),
        )
        sess.send("\x04")
        code = sess.wait_exit(timeout=20.0)
        _assert(code == 0, f"expected exit 0 after resume + Ctrl-D, got {code}")
        _assert(sess.is_cooked_mode(), "cooked termios must be restored on exit")


@scenario("non_tty_and_cli_modes", modes=("jvm", "native"))
def test_non_tty_and_cli_modes(target: Target, ws: Workspace) -> None:
    env = os.environ.copy()
    for var in ("NO_COLOR", "ATC_ASCII", "TMUX", "TMUX_PANE", "ATC_TUI", "ATC_DEBUG"):
        env.pop(var, None)
    env.update(ws.clean_env())

    # 1. -p scripted mode: answer on stdout (no ANSI), tool output on stderr.
    p = subprocess.run(
        target.command(ws, ["-C", str(ws.project), "-p", "run: 1 + 1"]),
        input="",
        capture_output=True,
        text=True,
        env=env,
        timeout=60,
    )
    _assert(p.returncode == 0, f"-p failed (rc={p.returncode}): stderr={p.stderr}")
    _assert("val res0: Int = 2" in p.stdout, f"-p stdout missing result: {p.stdout!r}")
    _assert("\x1b[" not in p.stdout, f"-p stdout must not contain ANSI escapes: {p.stdout!r}")
    _assert("run_scala" in p.stderr, f"-p stderr missing tool output: {p.stderr!r}")

    # 2. Piped stdin without a TTY falls back to PlainTerminal and exits cleanly on EOF.
    piped = subprocess.run(
        target.command(ws, ["-C", str(ws.project)]),
        input="hello piped\n",
        capture_output=True,
        text=True,
        env=env,
        timeout=60,
    )
    _assert(piped.returncode == 0, f"piped stdin failed (rc={piped.returncode}): stderr={piped.stderr}")
    _assert("echo: hello piped" in piped.stdout, f"piped stdout missing echo reply: {piped.stdout!r}")

    # 3. --version and --help passthrough (exercises execvp on native).
    ver = subprocess.run(target.command(ws, ["--version"]), capture_output=True, text=True, env=env, timeout=30)
    _assert(ver.returncode == 0 and ver.stdout.strip().startswith("atc "), f"bad --version: {ver.stdout!r}")
    hlp = subprocess.run(target.command(ws, ["--help"]), capture_output=True, text=True, env=env, timeout=30)
    _assert(hlp.returncode == 0 and "Usage: atc" in hlp.stdout, f"bad --help: {hlp.stdout!r}")

    # 4. Native-only: missing `--` separator exits 2 with usage.
    if target.name == "native":
        assert target.native_bin is not None
        bad = subprocess.run([str(target.native_bin)], capture_output=True, text=True, env=env, timeout=15)
        _assert(bad.returncode == 2 and "Usage: atc-tui" in bad.stderr, f"bad usage exit: {bad.returncode} {bad.stderr!r}")


# ── CLI Runner ───────────────────────────────────────────────────────────────

def discover_native_bin(repo_root: Path) -> Optional[Path]:
    matches = sorted(glob.glob(str(repo_root / "out" / "distTui.dest" / "atc-tui-*")))
    return Path(matches[0]).resolve() if matches else None


def main(argv: list[str]) -> int:
    repo_root = Path(__file__).resolve().parent.parent
    parser = argparse.ArgumentParser(description="Run PTY terminal-emulator TUI tests for JVM and/or Native ATC.")
    parser.add_argument("--mode", choices=("jvm", "native", "both"), default="both")
    parser.add_argument("--jar", type=Path, default=repo_root / "out" / "dist.dest" / "atc.jar")
    parser.add_argument("--lib-jar", type=Path, default=repo_root / "out" / "dist.dest" / "atc-lib.jar")
    parser.add_argument("--native-bin", type=Path, default=None)
    parser.add_argument("--java", default="java")
    parser.add_argument("--filter", default="", help="Only run scenarios matching this regex")
    parser.add_argument("--list", action="store_true", help="List available scenarios and exit")
    parser.add_argument("-v", "--verbose", action="store_true")
    args = parser.parse_args(argv)

    if args.list:
        for name, modes, _ in SCENARIOS:
            print(f"{name}  [{', '.join(modes)}]")
        return 0

    jar = args.jar.resolve()
    lib_jar = args.lib_jar.resolve()
    for p in (jar, lib_jar):
        if not p.is_file():
            print(f"error: missing distribution jar: {p} (run ./mill dist first)", file=sys.stderr)
            return 2

    targets: list[Target] = []
    if args.mode in ("native", "both"):
        native_bin = args.native_bin.resolve() if args.native_bin else discover_native_bin(repo_root)
        if not native_bin or not native_bin.is_file():
            print("error: missing native binary (run ./mill distTui or pass --native-bin)", file=sys.stderr)
            return 2
        targets.append(Target("native", args.java, jar, lib_jar, native_bin))
    if args.mode in ("jvm", "both"):
        targets.append(Target("jvm", args.java, jar, lib_jar))

    pattern = re.compile(args.filter) if args.filter else None
    passed = 0
    failed = 0
    for target in targets:
        print(f"=== Target: {target.name} ===")
        for name, modes, fn in SCENARIOS:
            if target.name not in modes:
                continue
            if pattern and not pattern.search(name):
                continue
            ws = make_workspace(f"atc-pty-{target.name}-{name}-")
            t0 = time.monotonic()
            try:
                fn(target, ws)
                dt = time.monotonic() - t0
                print(f"  PASS {target.name}:{name} ({dt:.2f}s)")
                passed += 1
            except Exception as exc:
                dt = time.monotonic() - t0
                print(f"  FAIL {target.name}:{name} ({dt:.2f}s)", file=sys.stderr)
                print(f"    {exc}", file=sys.stderr)
                failed += 1
            finally:
                shutil.rmtree(ws.root, ignore_errors=True)

    print(f"Summary: {passed} passed, {failed} failed")
    return 0 if failed == 0 and passed > 0 else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
