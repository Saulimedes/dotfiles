final: prev: {
  noctalia = prev.noctalia.overrideAttrs (old: {
    postPatch = (old.postPatch or "") + ''
      substituteInPlace src/shell/bar/widgets/workspaces_widget.cpp --replace-fail \
        "return m_hideWhenEmpty && isEmptyWorkspace(workspace);" \
        "return (m_hideWhenEmpty && isEmptyWorkspace(workspace)) || (!workspace.active && workspace.index > 5);"
    '';
  });
}
