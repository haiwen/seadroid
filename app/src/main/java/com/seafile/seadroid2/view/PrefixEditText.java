package com.seafile.seadroid2.view;

import android.content.Context;
import android.content.res.TypedArray;
import android.text.Editable;
import android.text.InputFilter;
import android.text.SpannableStringBuilder;
import android.text.Spanned;
import android.text.TextWatcher;
import android.text.style.ForegroundColorSpan;
import android.util.AttributeSet;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.appcompat.widget.AppCompatEditText;

import com.seafile.seadroid2.R;

/**
 * An EditText whose leading characters, the fixed prefix, are read only.
 *
 * <p>The prefix is part of the editable text instead of being drawn by a separate view, so
 * multi-line input wraps and scrolls as one single text block and the cursor stays inside it.
 *
 * <p>Guarantees:
 * <ul>
 *     <li>the prefix can never be deleted or replaced;</li>
 *     <li>the cursor and the selection can never be moved into the prefix;</li>
 *     <li>the buffer always starts with the prefix, including after {@link #setText} calls
 *     performed by autofill, instance state restore or application code.</li>
 * </ul>
 *
 * <p>Use {@link #getInput()} instead of {@link #getText()} to read the user typed part. The hint
 * is never displayed because the text is never empty.
 *
 * <p>Restrict the typed characters with {@code app:allowedCharacters} rather than
 * {@code android:digits}, because the latter also rewrites the text of the prefix.
 * {@code android:maxLength} is supported but counts the prefix as well.
 *
 * <p>The prefix is drawn in {@code app:prefixTextColor}, which defaults to the regular text
 * colour, to signal that it cannot be edited.
 *
 * <pre>
 * &lt;com.seafile.seadroid2.view.PrefixEditText
 *     android:layout_width="match_parent"
 *     android:layout_height="wrap_content"
 *     android:gravity="top|start"
 *     android:inputType="textMultiLine|textUri|textNoSuggestions"
 *     app:fixedPrefix="..."
 *     app:allowedCharacters="abcdefghijklmnopqrstuvwxyz0123456789-" /&gt;
 * </pre>
 */
public class PrefixEditText extends AppCompatEditText {

    /**
     * Null until the constructor has read the XML attribute. It stays null while the super
     * constructor runs, so every usage below has to be null safe.
     */
    @Nullable
    private String prefix;

    /**
     * Every character the user is allowed to type, or null when anything is accepted.
     */
    @Nullable
    private String allowedCharacters;

    /**
     * Colour of the prefix, or null to use the regular text colour.
     */
    @Nullable
    private ForegroundColorSpan prefixColorSpan;

    private boolean prefixFilterInstalled;

    private boolean prefixColorWatcherInstalled;

    /**
     * Guards the re-entrant {@link #onSelectionChanged} callback triggered by
     * {@link #setSelection}.
     */
    private boolean clampingSelection;

    /**
     * How many times the cursor placement may be postponed while the editable is still empty.
     */
    private static final int MOVE_CURSOR_MAX_ATTEMPTS = 3;


    public PrefixEditText(@NonNull Context context) {
        this(context, null);
    }

    public PrefixEditText(@NonNull Context context, @Nullable AttributeSet attrs) {
        this(context, attrs, androidx.appcompat.R.attr.editTextStyle);
    }

    public PrefixEditText(@NonNull Context context, @Nullable AttributeSet attrs, int defStyleAttr) {
        super(context, attrs, defStyleAttr);

        String declaredPrefix = "";
        if (attrs != null) {
            TypedArray a = context.obtainStyledAttributes(
                    attrs, R.styleable.PrefixEditText, defStyleAttr, 0);
            try {
                declaredPrefix = a.getString(R.styleable.PrefixEditText_fixedPrefix);
                allowedCharacters = a.getString(R.styleable.PrefixEditText_allowedCharacters);
                if (a.hasValue(R.styleable.PrefixEditText_prefixTextColor)) {
                    int color = a.getColor(R.styleable.PrefixEditText_prefixTextColor, 0);
                    prefixColorSpan = new ForegroundColorSpan(color);
                }
            } finally {
                a.recycle();
            }
        }

        ensurePrefixColorWatcher();

        if (declaredPrefix == null || declaredPrefix.isEmpty()) {
            // No fixed prefix, but app:allowedCharacters still has to be enforced.
            if (allowedCharacters != null) {
                installPrefixFilter();
            }
            return;
        }

        // Text declared in XML (or restored from instance state) becomes the user input part.
        Editable current = super.getText();
        String input = current == null ? "" : current.toString();
        if (input.startsWith(declaredPrefix)) {
            input = input.substring(declaredPrefix.length());
        }

        prefix = declaredPrefix;
        installPrefixFilter();
        setInput(input);
    }

    /**
     * Replaces the fixed prefix. Text that has already been typed is kept after the new prefix.
     */
    public void setFixedPrefix(@NonNull String newPrefix) {
        Editable current = getText();
        String input = current == null ? "" : current.toString();

        // Drop the previous prefix and a stale copy of the new one, so the input is never doubled.
        // A stale copy shows up when the text was restored from instance state before this call.
        if (prefix != null && input.startsWith(prefix)) {
            input = input.substring(prefix.length());
        }
        if (!newPrefix.isEmpty() && input.startsWith(newPrefix)) {
            input = input.substring(newPrefix.length());
        }

        this.prefix = newPrefix.isEmpty() ? null : newPrefix;
        installPrefixFilter();
        setInput(input);
    }

    /**
     * Sets the colour of the prefix, used to signal that it cannot be edited.
     *
     * @param color the prefix colour, or 0 to use the regular text colour
     */
    public void setPrefixTextColor(int color) {
        prefixColorSpan = color == 0 ? null : new ForegroundColorSpan(color);
        ensurePrefixColorWatcher();
        if (prefixColorSpan == null) {
            // Drop the colour applied before, otherwise it would stay on the prefix.
            removePrefixColorSpan();
            return;
        }
        applyPrefixColor();
    }

    /**
     * Restricts the characters the user may type. Programmatic {@link #setInput} calls are not
     * affected.
     *
     * @param allowedCharacters every accepted character, or null to accept anything
     */
    public void setAllowedCharacters(@Nullable String allowedCharacters) {
        this.allowedCharacters = allowedCharacters;
        if (allowedCharacters != null) {
            installPrefixFilter();
        }
    }

    @NonNull
    private String getFixedPrefix() {
        return prefix == null ? "" : prefix;
    }

    /**
     * @return the part of the text typed by the user, without the fixed prefix.
     */
    @NonNull
    public String getInput() {
        Editable editable = getText();
        if (editable == null) {
            return "";
        }
        int start = getFixedPrefix().length();
        return editable.length() <= start
                ? ""
                : editable.subSequence(start, editable.length()).toString();
    }

    /**
     * Replaces the user typed part and keeps the fixed prefix in place.
     */
    public void setInput(@Nullable CharSequence input) {
        SpannableStringBuilder value = new SpannableStringBuilder(getFixedPrefix());
        if (input != null) {
            value.append(input);
        }
        setText(value);
        moveCursorToEnd(value, MOVE_CURSOR_MAX_ATTEMPTS);
    }

    /**
     * Places the cursor at the end of the text actually held by the field.
     *
     * <p>The offset comes from {@link #getText()} rather than from the requested content, so a
     * selection beyond the text can never be applied.
     *
     * @param expected  the content that was just set, used to detect a pending text change
     * @param attempts  how many times the placement may be postponed while the field is still empty
     */
    private void moveCursorToEnd(@NonNull CharSequence expected, int attempts) {
        Editable text = getText();
        int length = text == null ? 0 : text.length();

        if (length == 0 && expected.length() > 0 && attempts > 0) {
            // The content is not stored yet, an offset would exceed the text.
            post(new Runnable() {
                @Override
                public void run() {
                    moveCursorToEnd(expected, attempts - 1);
                }
            });
            return;
        }

        setSelection(length);
    }

    @Override
    public void setText(CharSequence text, BufferType type) {
        String prefixToKeep = prefix;
        if (prefixToKeep == null) {
            // Also called from the super constructor, before this instance is initialized.
            super.setText(text, type);
            return;
        }

        String value = text == null ? "" : text.toString();
        CharSequence prefixed = value.startsWith(prefixToKeep) ? value : prefixToKeep + value;
        super.setText(prefixed, type);
    }

    @Override
    protected void onSelectionChanged(int selStart, int selEnd) {
        super.onSelectionChanged(selStart, selEnd);

        String currentPrefix = prefix;
        if (currentPrefix == null || clampingSelection) {
            return;
        }

        Editable text = getText();
        int[] selection = clampSelectionToPrefix(
                selStart, selEnd, currentPrefix.length(), text == null ? 0 : text.length());
        if (selection == null) {
            return;
        }

        clampingSelection = true;
        try {
            setSelection(selection[0], selection[1]);
        } finally {
            clampingSelection = false;
        }
    }

    /**
     * Moves a selection that reaches into the prefix behind it.
     *
     * <p>A text change temporarily leaves the field empty or shorter than the prefix, and
     * {@link #onSelectionChanged} is called in that state with an offset of 0. Applying a clamped
     * selection then would exceed the current text length and throw an
     * {@link IndexOutOfBoundsException}, so the current length is taken into account.
     *
     * @param textLength the length of the text currently held by the field
     * @return the selection to apply as {@code [start, end]}, or null to keep the current one
     */
    @Nullable
    static int[] clampSelectionToPrefix(int selStart, int selEnd, int prefixLength, int textLength) {
        if (prefixLength <= 0 || selStart < 0 || selEnd < 0) {
            return null;
        }
        if (textLength < prefixLength || (selStart >= prefixLength && selEnd >= prefixLength)) {
            // The content is not in place yet, or the selection is already behind the prefix.
            return null;
        }

        // Select all from the context menu or a tap inside the prefix ends up here.
        return new int[]{
                clampOffset(selStart, prefixLength, textLength),
                clampOffset(selEnd, prefixLength, textLength)};
    }

    private static int clampOffset(int offset, int min, int max) {
        return Math.max(min, Math.min(offset, max));
    }

    /**
     * Keeps the prefix colour in place while the text is edited.
     *
     * <p>A span lives inside the editable and is dropped whenever that range is replaced, for
     * example by {@link #setText}, a text change from the IME or a state restore. Re-applying it on
     * every change is therefore the only reliable way to keep the prefix coloured.
     */
    private void ensurePrefixColorWatcher() {
        if (prefixColorWatcherInstalled) {
            return;
        }
        prefixColorWatcherInstalled = true;

        addTextChangedListener(new TextWatcher() {
            @Override
            public void beforeTextChanged(CharSequence s, int start, int count, int after) {
            }

            @Override
            public void onTextChanged(CharSequence s, int start, int before, int count) {
            }

            @Override
            public void afterTextChanged(Editable s) {
                applyPrefixColor();
            }
        });
    }

    /**
     * Marks the prefix range with {@link #prefixColorSpan}, removing any span left behind by a
     * previous change.
     */
    private void applyPrefixColor() {
        Editable text = getText();
        final ForegroundColorSpan colorSpan = prefixColorSpan;
        if (text == null || colorSpan == null) {
            return;
        }

        int prefixLength = getFixedPrefix().length();
        if (prefixLength == 0 || text.length() < prefixLength) {
            return;
        }

        // Remove the span from wherever it sits now, then attach one instance to the prefix range.
        // The same span object must not cover two ranges at once.
        removePrefixColorSpan();
        text.setSpan(colorSpan, 0, prefixLength, Spanned.SPAN_EXCLUSIVE_EXCLUSIVE);
    }

    /**
     * Removes the prefix colour from the text, used when the colour is reset to the regular one.
     */
    private void removePrefixColorSpan() {
        Editable text = getText();
        if (text == null) {
            return;
        }

        ForegroundColorSpan[] existing = text.getSpans(0, text.length(), ForegroundColorSpan.class);
        for (ForegroundColorSpan span : existing) {
            text.removeSpan(span);
        }
    }

    private void installPrefixFilter() {
        if (prefixFilterInstalled) {
            return;
        }
        prefixFilterInstalled = true;

        // Append instead of replace so filters declared in XML (e.g. android:maxLength) survive,
        // and stay last so no other filter can truncate the prefix characters restored below.
        InputFilter[] existing = getFilters();
        InputFilter[] merged = new InputFilter[existing.length + 1];
        System.arraycopy(existing, 0, merged, 0, existing.length);
        merged[existing.length] = new PrefixFilter();
        setFilters(merged);
    }

    private final class PrefixFilter implements InputFilter {

        @Override
        public CharSequence filter(CharSequence source, int start, int end,
                                   Spanned dest, int dstart, int dend) {
            return filterEdit(dest, dstart, dend, source, start, end, prefix, allowedCharacters);
        }
    }

    /**
     * Decides what a single edit is allowed to do.
     *
     * <p>An {@link InputFilter} can only substitute the inserted text, the replaced range
     * {@code dstart..dend} is removed whatever the filter returns, so a rejected edit has to put
     * the removed prefix characters back by returning them as the replacement.
     *
     * @param dest              the text before the edit
     * @param dstart            start of the replaced range
     * @param dend              end of the replaced range
     * @param source            the text that should be inserted
     * @param start             start of the inserted range inside {@code source}
     * @param end               end of the inserted range inside {@code source}
     * @param prefix            the fixed prefix, or null when the field has none
     * @param allowedCharacters the accepted characters, or null to accept anything
     * @return null to insert {@code source} unchanged, otherwise the text to insert instead
     */
    @Nullable
    static CharSequence filterEdit(CharSequence dest, int dstart, int dend,
                                   CharSequence source, int start, int end,
                                   @Nullable String prefix, @Nullable String allowedCharacters) {
        if (prefix == null) {
            return restrict(source, start, end, allowedCharacters);
        }

        if (dest.length() == 0) {
            // The framework runs every InputFilter over the whole new content before storing it,
            // with an empty destination and dstart == dend == 0. The prefix is not part of the
            // editable yet, so there is nothing to protect and the content must be accepted as is:
            // rejecting it here would leave the field empty right after setText().
            return null;
        }

        int prefixLength = prefix.length();
        if (dstart >= prefixLength) {
            // The edit stays inside the user editable part.
            return stripAndRestrict(prefix, source, start, end, allowedCharacters);
        }

        CharSequence restored = dest.subSequence(
                dstart, Math.min(dend, Math.min(prefixLength, dest.length())));

        if (start >= end || dend < prefixLength) {
            // Typing into, or deleting inside, the prefix: put the touched characters back and
            // drop whatever the user was trying to insert. The restored text is returned as is,
            // the allowed characters must never filter the prefix itself.
            return restored;
        }

        // A range reaching the prefix boundary (select all, autofill): keep the prefix and apply
        // the edit to the user input part.
        CharSequence inserted = stripAndRestrict(prefix, source, start, end, allowedCharacters);
        if (inserted == null) {
            inserted = source.subSequence(start, end);
        }
        return restored.toString() + inserted;
    }

    /**
     * Applies {@link #stripDuplicatedPrefix} and {@link #restrict} in that order.
     *
     * @return the text to insert, or null when the source can be inserted unchanged
     */
    @Nullable
    private static CharSequence stripAndRestrict(String prefix, CharSequence source,
                                                int start, int end,
                                                @Nullable String allowedCharacters) {
        CharSequence stripped = stripDuplicatedPrefix(prefix, source, start, end);
        if (stripped == null) {
            return restrict(source, start, end, allowedCharacters);
        }
        CharSequence limited = restrict(stripped, 0, stripped.length(), allowedCharacters);
        // The stripped text is always different from the source, so it cannot be null.
        return limited == null ? stripped : limited;
    }

    /**
     * Drops a leading copy of the prefix, e.g. when the user pastes a complete url.
     *
     * @return the text that should be inserted, or null to keep the original one.
     */
    @Nullable
    private static CharSequence stripDuplicatedPrefix(String prefix,
                                                      CharSequence source, int start, int end) {
        int prefixLength = prefix.length();
        if (end - start > prefixLength
                && source.subSequence(start, start + prefixLength).toString().equals(prefix)) {
            return source.subSequence(start + prefixLength, end);
        }
        return null;
    }

    /**
     * Removes the characters that are not listed in {@code allowedCharacters}.
     *
     * @return null when nothing has to be removed, otherwise the text to insert instead, which is
     * empty when every character has been rejected
     */
    @Nullable
    private static CharSequence restrict(CharSequence source, int start, int end,
                                         @Nullable String allowedCharacters) {
        if (allowedCharacters == null) {
            return null;
        }

        StringBuilder kept = new StringBuilder(end - start);
        for (int i = start; i < end; i++) {
            char c = source.charAt(i);
            if (allowedCharacters.indexOf(c) >= 0) {
                kept.append(c);
            }
        }
        return kept.length() == end - start ? null : kept;
    }
}
