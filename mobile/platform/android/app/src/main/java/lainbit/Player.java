package lainbit;

import android.content.Intent;
import android.content.pm.ActivityInfo;
import android.graphics.Color;
import android.view.View;
import android.view.ViewGroup;
import android.view.WindowInsets;
import android.webkit.JavascriptInterface;
import android.webkit.WebChromeClient;
import android.webkit.WebResourceRequest;
import android.webkit.WebView;
import android.webkit.WebViewClient;

final class Player extends WebView {
    private final MainActivity activity;

    Player(MainActivity activity) {
        super(activity);
        this.activity = activity;
        setBackgroundColor(Color.TRANSPARENT);
        getSettings().setJavaScriptEnabled(true);
        getSettings().setMediaPlaybackRequiresUserGesture(false);
        addJavascriptInterface(this, "lainbit");
        setWebViewClient(new Outward());
        setWebChromeClient(new Fullscreen());
    }

    @JavascriptInterface
    public void report(int seconds, int phase) {
        post(() -> activity.follow(getId(), seconds, phase));
    }

    @Override
    protected void onWindowVisibilityChanged(int visibility) {
        super.onWindowVisibilityChanged(visibility);
        if (visibility != View.VISIBLE) {
            evaluateJavascript("halt()", null);
        }
    }

    private final class Outward extends WebViewClient {
        @Override
        public boolean shouldOverrideUrlLoading(WebView view, WebResourceRequest request) {
            if (request.hasGesture()) {
                activity.startActivity(new Intent(Intent.ACTION_VIEW, request.getUrl()));
            }
            return true;
        }
    }

    private final class Fullscreen extends WebChromeClient {
        private View shown;

        @Override
        public void onShowCustomView(View view, CustomViewCallback callback) {
            shown = view;
            shown.setBackgroundColor(Color.BLACK);
            activity.fullscreen = callback;
            window().addView(shown, new ViewGroup.LayoutParams(ViewGroup.LayoutParams.MATCH_PARENT,
                    ViewGroup.LayoutParams.MATCH_PARENT));
            window().getWindowInsetsController().hide(WindowInsets.Type.systemBars());
            activity.setRequestedOrientation(ActivityInfo.SCREEN_ORIENTATION_SENSOR_LANDSCAPE);
        }

        @Override
        public void onHideCustomView() {
            window().removeView(shown);
            window().getWindowInsetsController().show(WindowInsets.Type.systemBars());
            activity.setRequestedOrientation(ActivityInfo.SCREEN_ORIENTATION_UNSPECIFIED);
            activity.fullscreen = null;
            shown = null;
        }

        private ViewGroup window() {
            return (ViewGroup) activity.getWindow().getDecorView();
        }
    }
}
