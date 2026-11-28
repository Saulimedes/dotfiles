{ stdenvNoCC, fetchzip }:
stdenvNoCC.mkDerivation {
  pname = "thedot-cursor";
  version = "0.6";
  src = fetchzip {
    url = "https://bitbucket.org/sergiy_ilchuk/thedot/get/0362c13478d3.zip";
    hash = "sha256-QwgQPmm4n3QXnTWRnJ849kdxW1VfjzevuAk2hdEn9Us=";
  };
  installPhase = ''
    out_dir=$out/share/icons/TheDot-Light
    mkdir -p $out_dir
    cp -r Dot-Light/cursors $out_dir/
    printf '[Icon Theme]\nName=TheDot-Light\n' > $out_dir/index.theme
    cd $out_dir/cursors
    while read -r target names; do
      for n in $names; do [ -e "$n" ] || ln -s "$target" "$n"; done
    done <<EOF
    arrow context-menu
    grab pointer grabbing openhand closedhand
    xterm text vertical-text
    watch wait progress
    circle not-allowed no-drop
    fleur all-scroll
    sb_h_double_arrow ew-resize col-resize
    sb_v_double_arrow ns-resize row-resize
    bd_double_arrow nwse-resize
    fd_double_arrow nesw-resize
    top_side n-resize
    bottom_side s-resize
    left_side w-resize
    right_side e-resize
    ul_angle nw-resize
    ur_angle ne-resize
    ll_angle sw-resize
    lr_angle se-resize
    question_arrow help
    plus cell zoom-in zoom-out
    link alias
    EOF
  '';
}
