"""Headless checks for the existing document workflow (no Tk window needed)."""
from unittest.mock import Mock

from gui.app import TimeWarpApp


def test_cancelled_save_never_allows_replacing_buffer(monkeypatch):
    app = Mock()
    app._has_unsaved_changes.return_value = True
    app.modified = False  # Tk's dirty event may not have arrived yet.
    app.save_file.return_value = False
    monkeypatch.setattr("gui.app.messagebox.askyesnocancel", lambda *a: True)
    assert TimeWarpApp._confirm_discard(app) is False


def test_successful_save_allows_replacing_buffer(monkeypatch):
    app = Mock()
    app._has_unsaved_changes.return_value = True
    app.save_file.return_value = True
    monkeypatch.setattr("gui.app.messagebox.askyesnocancel", lambda *a: True)
    assert TimeWarpApp._confirm_discard(app) is True


def test_invalid_utf8_does_not_replace_editor(tmp_path, monkeypatch):
    path = tmp_path / "invalid.bas"
    path.write_bytes(b"\xff\xfe")
    app = Mock()
    app._confirm_discard.return_value = True
    monkeypatch.setattr("gui.app.filedialog.askopenfilename", lambda **kw: str(path))
    report = Mock()
    monkeypatch.setattr("gui.app.messagebox.showerror", report)
    TimeWarpApp.load_file(app)
    report.assert_called_once()
    app.editor_text.delete.assert_not_called()


def test_save_clears_tk_dirty_flag(tmp_path):
    app = Mock()
    app.current_file = str(tmp_path / "hello.bas")
    app._editor_program.return_value = '10 PRINT "HELLO"'
    assert TimeWarpApp.save_file(app) is True
    app._text_widget.return_value.edit_modified.assert_called_once_with(False)
    assert not app.modified
