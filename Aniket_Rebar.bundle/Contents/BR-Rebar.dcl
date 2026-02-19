bredit_dialog : dialog {
    label = "Rebar DLC Editor";
    : row {
        : edit_box { key = "dia"; label = "Diameter (mm)"; edit_width = 8; }
        : edit_box { key = "cover"; label = "Cover (mm)"; edit_width = 8; }
    }
    : edit_box { key = "barmark"; label = "Bar Mark"; edit_width = 25; }
    : spacer { height = 0.5; }
    : toggle { 
        key = "reducelen"; 
        label = "Reduce length at start/end by cover"; 
        value = "1"; 
    }
    : spacer { height = 1; }
    ok_cancel;
}