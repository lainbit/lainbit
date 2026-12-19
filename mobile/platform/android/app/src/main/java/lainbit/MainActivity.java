package lainbit;

import android.app.Activity;
import android.content.res.Configuration;
import android.graphics.Insets;
import android.os.Bundle;
import android.text.Editable;
import android.text.TextWatcher;
import android.view.KeyEvent;
import android.view.MotionEvent;
import android.view.View;
import android.view.WindowInsets;
import android.view.WindowInsetsController;
import android.view.inputmethod.EditorInfo;
import android.view.inputmethod.InputConnection;
import android.view.inputmethod.InputConnectionWrapper;
import android.webkit.WebChromeClient;
import android.widget.EditText;
import android.widget.TextView;
import android.window.OnBackInvokedDispatcher;

public final class MainActivity
        extends Activity implements View.OnClickListener, View.OnLayoutChangeListener, Runnable {
    static {
        System.loadLibrary("lainbit");
    }

    private long session;

    native long start(String folder);

    native void stop(long session);

    WebChromeClient.CustomViewCallback fullscreen;

    private float touchX;
    private float touchY;

    native void tap(long session, int view, int offset, float across, float down);

    native void typed(long session, int view, String text, int caret);

    native void selected(long session, int view, int start, int end);

    native void erased(long session, int view);

    native boolean back(long session);

    native void inset(long session, int left, int top, int right, int bottom);

    native void laid(long session, int view, int width, int height);

    native void followed(long session, int view, int seconds, int phase);

    native void wake(long session);

    native void resize(long session);

    @Override
    public void run() {
        wake(session);
    }

    @Override
    protected void onCreate(Bundle state) {
        super.onCreate(state);
        session = start(getFilesDir().getAbsolutePath());
        getWindow().getDecorView().setOnApplyWindowInsetsListener((view, insets) -> {
            Insets bars =
                    insets.getInsets(WindowInsets.Type.systemBars() | WindowInsets.Type.ime());
            inset(session, bars.left, bars.top, bars.right, bars.bottom);
            return view.onApplyWindowInsets(insets);
        });
        getOnBackInvokedDispatcher().registerOnBackInvokedCallback(
                OnBackInvokedDispatcher.PRIORITY_DEFAULT, () -> {
                    if (fullscreen != null) {
                        fullscreen.onCustomViewHidden();
                    } else if (!back(session)) {
                        finish();
                    }
                });
    }

    @Override
    public void onConfigurationChanged(Configuration changed) {
        super.onConfigurationChanged(changed);
        resize(session);
    }

    @Override
    protected void onDestroy() {
        stop(session);
        session = 0;
        super.onDestroy();
    }

    @Override
    public void onClick(View view) {
        tap(session, view.getId(), view instanceof TextView words ? touched(words) : 0, touchX,
                touchY);
    }

    @Override
    public boolean dispatchTouchEvent(MotionEvent event) {
        touchX = event.getRawX();
        touchY = event.getRawY();
        return super.dispatchTouchEvent(event);
    }

    private int touched(TextView words) {
        int[] corner = new int[2];
        words.getLocationOnScreen(corner);
        int units = words.getOffsetForPosition(touchX - corner[0], touchY - corner[1]);
        return Character.codePointCount(words.getText(), 0, Math.max(0, units));
    }

    @Override
    public void onLayoutChange(View view, int left, int top, int right, int bottom, int oldLeft,
            int oldTop, int oldRight, int oldBottom) {
        laid(session, view.getId(), right - left, bottom - top);
    }

    void follow(int view, int seconds, int phase) {
        followed(session, view, seconds, phase);
    }

    void setDaylight(boolean on) {
        int dark = WindowInsetsController.APPEARANCE_LIGHT_STATUS_BARS
                | WindowInsetsController.APPEARANCE_LIGHT_NAVIGATION_BARS;
        getWindow().getDecorView().post(() -> {
            WindowInsetsController controller = getWindow().getInsetsController();
            controller.setSystemBarsAppearance(on ? dark : 0, dark);
        });
    }

    private void settle() {
        getWindow().getDecorView().post(() -> {
            if (!(getCurrentFocus() instanceof Entry)) {
                getWindow().getInsetsController().hide(WindowInsets.Type.ime());
            }
        });
    }

    static final class Entry extends EditText implements TextWatcher {
        private final MainActivity activity;

        Entry(MainActivity activity) {
            super(activity);
            this.activity = activity;
            setImeOptions(EditorInfo.IME_FLAG_NO_FULLSCREEN | EditorInfo.IME_FLAG_NO_EXTRACT_UI);
            addTextChangedListener(this);
        }

        void write(String text) {
            getText().replace(0, getText().length(), text);
        }

        void edit(int offset) {
            setSelection(Character.offsetByCodePoints(getText(), 0, offset));
            requestFocus();
            post(() -> activity.getWindow().getInsetsController().show(WindowInsets.Type.ime()));
        }

        private int points(int units) {
            return Character.codePointCount(getText(), 0, units);
        }

        private boolean erasesBackwards() {
            return getSelectionStart() == 0 && getSelectionEnd() == 0;
        }

        @Override
        protected void onSelectionChanged(int start, int end) {
            super.onSelectionChanged(start, end);
            if (activity != null && start >= 0) {
                activity.selected(activity.session, getId(), points(start), points(end));
            }
        }

        @Override
        protected void onDetachedFromWindow() {
            super.onDetachedFromWindow();
            activity.settle();
        }

        @Override
        public boolean onKeyDown(int code, KeyEvent event) {
            if (code == KeyEvent.KEYCODE_DEL && erasesBackwards()) {
                activity.erased(activity.session, getId());
                return true;
            }
            return super.onKeyDown(code, event);
        }

        @Override
        public InputConnection onCreateInputConnection(EditorInfo info) {
            return new InputConnectionWrapper(super.onCreateInputConnection(info), true) {
                @Override
                public boolean deleteSurroundingText(int before, int after) {
                    if (before > 0 && erasesBackwards()) {
                        activity.erased(activity.session, getId());
                        return true;
                    }
                    return super.deleteSurroundingText(before, after);
                }
            };
        }

        @Override
        public void beforeTextChanged(CharSequence text, int start, int count, int after) {
        }

        @Override
        public void onTextChanged(CharSequence text, int start, int before, int count) {
        }

        @Override
        public void afterTextChanged(Editable text) {
            activity.typed(activity.session, getId(), text.toString(),
                    points(Math.max(0, getSelectionEnd())));
        }
    }
}
