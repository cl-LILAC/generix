# Parking windows and arranging displays

## Keep a window running off screen

Press **Super+Shift+P** on the focused window, or choose **Park in Shadow Realm** in its window menu.
Generix frees the tile and keeps the window alive for this session. It disappears from the monitors,
Activity lists, Mission Control and Alt+Tab. Parking does not add a monitor or extend the mouse area.

Press **Super+Space** to open Meta-Run. Type the window name, or type `#shadow realm` to list parked
windows. Choose the **WIN** row and press **Enter**. The same window returns to the current Activity
on the display where you opened Meta-Run. It stays visible across focus changes. If another window
is fullscreen there, recalling a window takes that display out of fullscreen.

### SilverBullet

Once you start SilverBullet, Generix parks its main windows automatically. Search for `silverbullet`
in Meta-Run and pick the row marked **Shadow Realm** to work with it. Use **Super+Q** to send it back.
To close the window for real, choose **Close without parking** in the window menu or run
`>close-window-without-parking` in Meta-Run. A client's own **×** or **Quit** can still close it.

In **Settings Studio** (**Super+,**), edit `:shadow-realm-apps` and press **Apply** or **Enter**.
The default is `silverbullet`. Use commas between application IDs, or clear the field to turn off
automatic parking. Generix matches whole IDs without regard to case. A matching document title alone
has no effect. The rule applies to new external application windows and to Generix Close. Dialogs
marked transient are exempt. Manually parking any other app leaves its ordinary Close behavior intact.

## Send a window to a display

Press **Super+Ctrl+2** to send the focused window to display 2. Digits 1 through 9 follow the
connected output list. For all destinations type `>send window to display` in Meta-Run. Check
the size and position beside each number. The same window stays focused in its Activity.
Choose the original number to move back. To bind a different chord, give
`generix.session:send-window-to-display` the one-based number as its command argument.

## Use different layouts on two monitors

1. Open **Display Arranger** from Meta-Run and select the main monitor. Use **Set Primary** if needed.
2. Click **Window layout** until it shows **BSP**. Select the second display and choose **Tabbed**.
3. Click **Apply** to try it. Choose **Keep Changes** within 10 seconds to save this monitor profile.
   Choose **Revert Now** or let the timer expire to go back.

**BSP**, **Tabbed** and **Floating** pin a display to its own layout across Activities. **Follow Activity**
is the default for existing profiles. All displays set to follow share the current Activity's layout.

Use **Super+Tab** to cycle layouts on the focused display. **Super+B** selects BSP, **Super+M** toggles
tabs and **Super+Shift+F** toggles floating. Clicking a top bar's layout button acts on that display
even if keyboard focus is elsewhere. These changes are live. Use Display Arranger to save your choices.

## Put status at the top and keep a single bottom panel

In **Settings Studio**, set `:chrome-mode` to `:front-panel+top-strip`. The default `:top-bar-outputs`
value of `:all` gives every display its own top strip at its own scale. The bottom Front Panel stays on
the primary display unless you explicitly choose **Front Panel Here** in Display Arranger.

Choose `:panel` for `:top-bar-outputs` to limit the strip to the Front Panel display. Choose
`:front-panel` for `:chrome-mode` to hide all top strips and reclaim their space.

The stock Top Strip includes `:temp-display`. Open **Bar Customizer** from Meta-Run and use **Show**
to add it to the Front Panel or hide it on either bar. It displays CPU and GPU temperatures when
available. Narrow bars prioritize the CPU. A dash pair indicates no reading. The warning color starts
at 75°C and the hot color at 90°C. The meter samples at most once every four seconds.
