--* omarchy unbinds

-- try the defaults first.
local function swap_binds_wsmon()
    -- o.bind("SUPER + TAB", "Next workspace", hl.dsp.focus({ workspace = "m+1" }))
    -- o.bind("SUPER + SHIFT + TAB", "Previous workspace", hl.dsp.focus({ workspace = "m-1" }))
    hl.unbind("SUPER + TAB")
    hl.unbind("SUPER + SHIFT + TAB")

    -- o.bind("CTRL + ALT + TAB", "Focus on next monitor", hl.dsp.focus({ monitor = "+1" }))
    -- o.bind("CTRL + ALT + SHIFT + TAB", "Focus on previous monitor", hl.dsp.focus({ monitor = "-1" }))
    hl.unbind("CTRL + ALT + TAB")
    hl.unbind("CTRL + ALT + SHIFT + TAB")
    o.bind("SUPER + TAB", "Focus on next monitor", hl.dsp.focus({ monitor = "+1" }))
    o.bind("SUPER + SHIFT + TAB", "Focus on previous monitor", hl.dsp.focus({ monitor = "-1" }))
end

-- these don't do anything useful in emacs
-- hl.unbind("ALT + TAB") -- complete-symbol
-- hl.unbind("ALT + SHIFT + TAB")
-- hl.unbind("ALT + TAB")
-- hl.unbind("ALT + SHIFT + TAB")
-- hl.unbind("CTRL + ALT + TAB")
-- hl.unbind("CTRL + ALT + SHIFT + TAB")
