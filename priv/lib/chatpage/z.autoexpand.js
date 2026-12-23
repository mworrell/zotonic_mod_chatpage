/* Fit the textarea to its content, including paste and deletion. */
$.widget("ui.autoexpand", {
    _init: function() {
        const $input = $(this.element);
        const input = $input[0];
        const { minheight, maxheight } = { ...$.ui.autoexpand.defaults, ...this.options };

        function setHeight() {
            // Measure from the rows attribute each time. Reusing the previous
            // height compounds fractional pixel rounding in Safari.
            input.style.height = "auto";
            input.style.overflowY = "hidden";
            const style = getComputedStyle(input);
            const border = parseFloat(style.borderTopWidth) + parseFloat(style.borderBottomWidth);
            const natural = input.scrollHeight + border;
            const height = Math.max(minheight, Math.min(natural, maxheight));
            const inset = style.boxSizing === "border-box"
                ? 0
                : border + parseFloat(style.paddingTop) + parseFloat(style.paddingBottom);
            input.style.height = (height - inset) + "px";
            input.style.overflowY = natural > height ? "auto" : "hidden";
        }

        $input.off("input.autoexpand").on("input.autoexpand", setHeight);
        setHeight();
    }
});

$.ui.autoexpand.defaults = {
    maxheight: 200,
    minheight: 10
};
