// The script of a separate window of TIM (mirror.html, see mirrorWindow.ts).
// It tells the page that opened the window when the window has loaded, and
// again when that page is loaded anew, as after a reload, so that the page
// can use the window again. It also closes the window: Esc closes this one,
// and Shift+Esc or the button with data-tim-close-all closes all of them.
// It runs only on these events, never on a timer.
(function () {
    "use strict";
    var WINDOW_PREFIX = "tim-window:";
    var BOUNDS_PREFIX = "timWindow:";

    // Size and place are saved by the kind of the window, the part of its
    // name after the prefix, so there is one saved item for each kind.
    function kind() {
        if (window.name.indexOf(WINDOW_PREFIX) !== 0) {
            return undefined;
        }
        return window.name.slice(WINDOW_PREFIX.length).split(":")[0];
    }

    function saveBounds() {
        var k = kind();
        if (!k) {
            return;
        }
        try {
            window.localStorage.setItem(
                BOUNDS_PREFIX + k,
                JSON.stringify({
                    left: window.screenX,
                    top: window.screenY,
                    width: window.outerWidth,
                    height: window.outerHeight,
                })
            );
        } catch (e) {
            // Saved bounds are only a help.
        }
    }

    // Gives the focus back to the page that raised this window.
    window.timReturnFocus = function () {
        try {
            if (window.opener) {
                window.opener.focus();
            }
        } catch (e) {
            // The opener is no longer a page of TIM.
        }
    };

    function attach() {
        try {
            var opener = window.opener;
            if (opener && opener.timAttachWindow) {
                opener.timAttachWindow(window);
            }
        } catch (e) {
            // The opener is no longer a page of TIM.
        }
    }

    // A window can be moved without an event, so the place is saved also
    // when the user leaves the window.
    window.addEventListener("resize", saveBounds);
    window.addEventListener("blur", saveBounds);
    window.addEventListener("pagehide", function () {
        saveBounds();
        // The page checks whether the window was closed or reloaded.
        try {
            var opener = window.opener;
            if (opener && opener.timWindowLeft) {
                opener.timWindowLeft(window);
            }
        } catch (e) {
            // The opener is no longer a page of TIM.
        }
    });
    var channel = window.BroadcastChannel
        ? new BroadcastChannel("tim-mirror")
        : undefined;

    function closeAll() {
        // The other windows get the message; a sender does not.
        if (channel) {
            channel.postMessage("close-all");
        }
        saveBounds();
        window.close();
    }

    if (channel) {
        channel.onmessage = function (e) {
            if (e.data === "page") {
                attach();
            } else if (e.data === "close-all") {
                saveBounds();
                window.close();
            }
        };
    }
    document.addEventListener("click", function (e) {
        var t = e.target;
        if (t instanceof Element && t.closest("[data-tim-close-all]")) {
            closeAll();
        }
    });
    document.addEventListener("keydown", function (e) {
        if (e.key !== "Escape") {
            return;
        }
        if (e.shiftKey) {
            closeAll();
        } else {
            saveBounds();
            window.close();
        }
    });
    attach();
})();
