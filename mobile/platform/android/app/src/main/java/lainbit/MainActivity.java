package lainbit;

import android.app.Activity;
import android.Manifest;
import android.content.ActivityNotFoundException;
import android.content.Intent;
import android.content.pm.PackageManager;
import android.content.res.Configuration;
import android.graphics.Bitmap;
import android.graphics.ImageDecoder;
import android.graphics.Insets;
import android.net.Uri;
import android.os.Bundle;
import android.provider.CalendarContract;
import android.provider.MediaStore;
import android.text.Editable;
import android.text.TextWatcher;
import android.util.Size;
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
import android.widget.SeekBar;
import android.widget.TextView;
import android.window.OnBackInvokedDispatcher;
import androidx.core.content.FileProvider;
import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;

public final class MainActivity
        extends Activity implements View.OnClickListener, View.OnLayoutChangeListener,
                SeekBar.OnSeekBarChangeListener, Runnable {
    static {
        System.loadLibrary("lainbit");
    }

    private static final int PICKING = 1;
    private static final int TAKING = 2;
    private static final int LISTENING = 3;
    private static final int SAVING = 4;
    private static final int BRINGING = 5;
    private static final int QUALITY = 84;

    private long session;

    native long start(String folder);

    native void stop(long session);

    WebChromeClient.CustomViewCallback fullscreen;

    private float touchX;
    private float touchY;

    native void tap(long session, int view, int offset, float across, float down,
            float inwardAcross, float inwardDown);

    native void typed(long session, int view, String text, int caret);

    native void selected(long session, int view, int start, int end);

    native void erased(long session, int view);

    native boolean back(long session);

    native void inset(long session, int left, int top, int right, int bottom);

    native void laid(long session, int view, int width, int height);

    native void followed(long session, int view, int seconds, int phase);

    native void pointed(long session, int view, String name);

    native void chosen(long session, String address);

    native void permitted(long session, boolean isAllowed);

    native void dragged(long session, int view, int position);

    native void hidden(long session);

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
    protected void onStop() {
        hidden(session);
        super.onStop();
    }

    @Override
    protected void onDestroy() {
        stop(session);
        session = 0;
        super.onDestroy();
    }

    @Override
    public void onClick(View view) {
        int[] corner = new int[2];
        view.getLocationOnScreen(corner);
        tap(session, view.getId(), view instanceof TextView words ? touched(words) : 0, touchX,
                touchY, touchX - corner[0], touchY - corner[1]);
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

    void point(int view, String name) {
        pointed(session, view, name);
    }

    void pickPicture() {
        startActivityForResult(new Intent(MediaStore.ACTION_PICK_IMAGES), PICKING);
    }

    void takePicture() {
        startActivityForResult(
                new Intent(MediaStore.ACTION_IMAGE_CAPTURE).putExtra(MediaStore.EXTRA_OUTPUT, photo()),
                TAKING);
    }

    void saveFile(String name) {
        startActivityForResult(
                new Intent(Intent.ACTION_CREATE_DOCUMENT)
                        .addCategory(Intent.CATEGORY_OPENABLE)
                        .setType("application/zip")
                        .putExtra(Intent.EXTRA_TITLE, name),
                SAVING);
    }

    void chooseFile() {
        startActivityForResult(
                new Intent(Intent.ACTION_OPEN_DOCUMENT)
                        .addCategory(Intent.CATEGORY_OPENABLE)
                        .setType("*/*"),
                BRINGING);
    }

    boolean carry(String from, String to) {
        try (InputStream source = getContentResolver().openInputStream(Uri.parse(from));
                OutputStream target = getContentResolver().openOutputStream(Uri.parse(to), "wt")) {
            source.transferTo(target);
            return true;
        } catch (IOException | RuntimeException problem) {
            return false;
        }
    }

    boolean addReminder(String title, String details, long start) {
        try {
            startActivity(new Intent(Intent.ACTION_INSERT, CalendarContract.Events.CONTENT_URI)
                    .putExtra(CalendarContract.Events.TITLE, title)
                    .putExtra(CalendarContract.Events.DESCRIPTION, details)
                    .putExtra(CalendarContract.Events.RRULE, "FREQ=DAILY")
                    .putExtra(CalendarContract.EXTRA_EVENT_BEGIN_TIME, start)
                    .putExtra(CalendarContract.EXTRA_EVENT_END_TIME, start + 15 * 60 * 1000));
            return true;
        } catch (ActivityNotFoundException problem) {
            return false;
        }
    }

    private Uri photo() {
        return FileProvider.getUriForFile(
                this, getPackageName() + ".photos", new File(getCacheDir(), "photo.jpg"));
    }

    @Override
    protected void onActivityResult(int request, int result, Intent data) {
        super.onActivityResult(request, result, data);
        if (result == RESULT_OK) {
            chosen(session, (request == TAKING ? photo() : data.getData()).toString());
        }
    }

    void askMicrophone() {
        requestPermissions(new String[] {Manifest.permission.RECORD_AUDIO}, LISTENING);
    }

    @Override
    public void onRequestPermissionsResult(int request, String[] permissions, int[] results) {
        super.onRequestPermissionsResult(request, permissions, results);
        permitted(session, results.length > 0 && results[0] == PackageManager.PERMISSION_GRANTED);
    }

    @Override
    public void onProgressChanged(SeekBar bar, int position, boolean isTouched) {
        if (isTouched) {
            dragged(session, bar.getId(), position);
        }
    }

    @Override
    public void onStartTrackingTouch(SeekBar bar) {
    }

    @Override
    public void onStopTrackingTouch(SeekBar bar) {
    }

    boolean shrink(String from, String to, int longest) {
        ImageDecoder.Source source =
                ImageDecoder.createSource(getContentResolver(), Uri.parse(from));
        try (OutputStream file = new FileOutputStream(to)) {
            return ImageDecoder
                    .decodeBitmap(source,
                            (decoder, info, origin) -> {
                                Size size = info.getSize();
                                int side = Math.max(size.getWidth(), size.getHeight());
                                float share = Math.min(1f, (float) longest / side);
                                decoder.setTargetSize(Math.max(1, Math.round(size.getWidth() * share)),
                                        Math.max(1, Math.round(size.getHeight() * share)));
                                decoder.setAllocator(ImageDecoder.ALLOCATOR_SOFTWARE);
                            })
                    .compress(Bitmap.CompressFormat.WEBP_LOSSY, QUALITY, file);
        } catch (IOException problem) {
            return false;
        }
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
        public void onEditorAction(int action) {
            if (action == EditorInfo.IME_ACTION_DONE) {
                activity.typed(activity.session, getId(), getText() + "\n", points(getText().length()));
            }
            super.onEditorAction(action);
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
