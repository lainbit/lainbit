package lainbit;

import android.opengl.GLES30;
import android.opengl.GLSurfaceView;
import android.opengl.Matrix;
import android.view.GestureDetector;
import android.view.MotionEvent;
import android.view.ScaleGestureDetector;

import java.io.IOException;
import java.io.InputStream;
import java.io.UncheckedIOException;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.FloatBuffer;
import java.nio.IntBuffer;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;

import javax.microedition.khronos.egl.EGLConfig;
import javax.microedition.khronos.opengles.GL10;

final class Sculpture extends GLSurfaceView implements GLSurfaceView.Renderer {
    private static final String VERTEX = """
            #version 300 es
            uniform mat4 view;
            layout(location = 0) in vec3 position;
            layout(location = 1) in vec3 normal;
            out vec3 facing;
            void main() {
                facing = normal;
                gl_Position = view * vec4(position, 1.0);
            }
            """;

    private static final String FRAGMENT = """
            #version 300 es
            precision highp float;
            uniform vec4 paint;
            uniform vec3 glow;
            uniform bool isFlat;
            in vec3 facing;
            out vec4 color;
            void main() {
                vec3 n = normalize(gl_FrontFacing ? facing : -facing);
                vec3 light = mix(vec3(0.34, 0.3, 0.38), vec3(0.74), n.y * 0.5 + 0.5);
                light += 0.42 * max(dot(n, normalize(vec3(5.0, 6.0, 9.0))), 0.0);
                light += vec3(0.24, 0.27, 0.33) * max(dot(n, normalize(vec3(-7.0, 2.0, -8.0))), 0.0);
                color = isFlat ? paint : vec4(min(paint.rgb * light + glow, 1.0), paint.a);
            }
            """;

    private static final int STRIDE = 6 * Float.BYTES;
    private static final float STEEPEST = 1.45f;

    private record Piece(String name, String file, int positions, int vertices, int indices,
            int triangles, float[] low, float[] step, float[] paint, float[] glow,
            boolean isTouchable) {
    }

    private record Mesh(int array, int count) {
    }

    private final MainActivity activity;
    private final GestureDetector taps;
    private final ScaleGestureDetector pinches;
    private final Map<String, Mesh> meshes = new HashMap<>();
    private final Set<String> asked = new HashSet<>();
    private final float[] middle = {0, 1100, 0};
    private final float[] aim = {0, 1100, 0};
    private final float[] ground = {0, 0, 0};
    private final float[] whole = new float[16];
    private List<Piece> pieces = List.of();
    private float distance = 2600;
    private float aimed = 2600;
    private boolean isFlying;
    private float yaw;
    private float pitch;
    private float lastX;
    private float lastY;
    private boolean isTurning;
    private ExecutorService loader;
    private int program;
    private int width = 1;
    private int height = 1;

    Sculpture(MainActivity activity) {
        super(activity);
        this.activity = activity;
        taps = new GestureDetector(activity, new Taps());
        pinches = new ScaleGestureDetector(activity, new Pinches());
        setEGLContextClientVersion(3);
        setEGLConfigChooser(8, 8, 8, 8, 24, 0);
        setPreserveEGLContextOnPause(true);
        setRenderer(this);
        setRenderMode(RENDERMODE_WHEN_DIRTY);
    }

    void show(String scene) {
        String[] lines = scene.split("\n");
        float[] camera = numbers(lines[0]);
        List<Piece> next = new ArrayList<>();
        for (int index = 1; index < lines.length; index++) {
            next.add(piece(lines[index].split("\t")));
        }
        queueEvent(() -> {
            pieces = next;
            System.arraycopy(camera, 4, ground, 0, 3);
            boolean isMoved = aimed != camera[3] || aim[0] != camera[0] || aim[1] != camera[1]
                    || aim[2] != camera[2];
            System.arraycopy(camera, 0, aim, 0, 3);
            aimed = camera[3];
            isFlying |= isMoved;
            loadMissing();
        });
        requestRender();
    }

    private static Piece piece(String[] fields) {
        float[] shape = numbers(fields[2]);
        float[] look = numbers(fields[3]);
        int[] layout = new int[4];
        String[] offsets = fields[1].split(" ");
        for (int index = 0; index < layout.length; index++) {
            layout[index] = Integer.parseInt(offsets[index + 1]);
        }
        return new Piece(fields[0], offsets[0], layout[0], layout[1], layout[2], layout[3],
                new float[] {shape[0], shape[1], shape[2]},
                new float[] {shape[3], shape[4], shape[5]},
                new float[] {look[0], look[1], look[2], look[3]},
                new float[] {look[4], look[5], look[6]}, look[7] > 0);
    }

    private static float[] numbers(String line) {
        String[] words = line.split(" ");
        float[] found = new float[words.length];
        for (int index = 0; index < words.length; index++) {
            found[index] = Float.parseFloat(words[index]);
        }
        return found;
    }

    private void loadMissing() {
        if (program == 0) {
            return;
        }
        List<Piece> missing = new ArrayList<>();
        for (Piece piece : pieces) {
            if (asked.add(piece.name)) {
                missing.add(piece);
            }
        }
        if (!missing.isEmpty()) {
            loader.execute(() -> load(missing));
        }
    }

    private void load(List<Piece> missing) {
        String open = "";
        ByteBuffer bytes = null;
        for (Piece piece : missing) {
            if (!piece.file.equals(open)) {
                bytes = read(piece.file);
                open = piece.file;
            }
            IntBuffer corners = ByteBuffer.allocateDirect(piece.triangles * 3 * Integer.BYTES)
                    .order(ByteOrder.nativeOrder()).asIntBuffer();
            for (int index = 0; index < piece.triangles * 3; index++) {
                corners.put(bytes.getInt(piece.indices + index * Integer.BYTES));
            }
            corners.rewind();
            FloatBuffer points = shaped(piece, bytes, corners);
            queueEvent(() -> meshes.put(piece.name, uploaded(points, corners)));
        }
        requestRender();
    }

    private ByteBuffer read(String file) {
        try (InputStream source = activity.getAssets().open(file)) {
            return ByteBuffer.wrap(source.readAllBytes()).order(ByteOrder.LITTLE_ENDIAN);
        } catch (IOException problem) {
            throw new UncheckedIOException(problem);
        }
    }

    private static FloatBuffer shaped(Piece piece, ByteBuffer bytes, IntBuffer corners) {
        float[] points = new float[piece.vertices * 6];
        for (int index = 0; index < piece.vertices; index++) {
            int from = piece.positions + index * 3 * Short.BYTES;
            float[] raw = new float[3];
            for (int axis = 0; axis < 3; axis++) {
                raw[axis] = piece.low[axis]
                        + (bytes.getShort(from + axis * Short.BYTES) & 0xffff) * piece.step[axis];
            }
            points[index * 6] = raw[0];
            points[index * 6 + 1] = raw[2];
            points[index * 6 + 2] = -raw[1];
        }
        for (int index = 0; index < corners.limit(); index += 3) {
            int a = corners.get(index) * 6;
            int b = corners.get(index + 1) * 6;
            int c = corners.get(index + 2) * 6;
            float ux = points[b] - points[a];
            float uy = points[b + 1] - points[a + 1];
            float uz = points[b + 2] - points[a + 2];
            float vx = points[c] - points[a];
            float vy = points[c + 1] - points[a + 1];
            float vz = points[c + 2] - points[a + 2];
            for (int corner : new int[] {a, b, c}) {
                points[corner + 3] += uy * vz - uz * vy;
                points[corner + 4] += uz * vx - ux * vz;
                points[corner + 5] += ux * vy - uy * vx;
            }
        }
        FloatBuffer packed = ByteBuffer.allocateDirect(points.length * Float.BYTES)
                .order(ByteOrder.nativeOrder()).asFloatBuffer();
        packed.put(points).rewind();
        return packed;
    }

    private static Mesh uploaded(FloatBuffer points, IntBuffer corners) {
        int[] array = new int[1];
        int[] buffers = new int[2];
        GLES30.glGenVertexArrays(1, array, 0);
        GLES30.glGenBuffers(2, buffers, 0);
        GLES30.glBindVertexArray(array[0]);
        GLES30.glBindBuffer(GLES30.GL_ARRAY_BUFFER, buffers[0]);
        GLES30.glBufferData(GLES30.GL_ARRAY_BUFFER, points.limit() * Float.BYTES, points,
                GLES30.GL_STATIC_DRAW);
        GLES30.glBindBuffer(GLES30.GL_ELEMENT_ARRAY_BUFFER, buffers[1]);
        GLES30.glBufferData(GLES30.GL_ELEMENT_ARRAY_BUFFER, corners.limit() * Integer.BYTES,
                corners, GLES30.GL_STATIC_DRAW);
        for (int slot = 0; slot < 2; slot++) {
            GLES30.glEnableVertexAttribArray(slot);
            GLES30.glVertexAttribPointer(slot, 3, GLES30.GL_FLOAT, false, STRIDE,
                    slot * 3 * Float.BYTES);
        }
        GLES30.glBindVertexArray(0);
        return new Mesh(array[0], corners.limit());
    }

    @Override
    public void onSurfaceCreated(GL10 unused, EGLConfig config) {
        meshes.clear();
        asked.clear();
        program = GLES30.glCreateProgram();
        GLES30.glAttachShader(program, compiled(GLES30.GL_VERTEX_SHADER, VERTEX));
        GLES30.glAttachShader(program, compiled(GLES30.GL_FRAGMENT_SHADER, FRAGMENT));
        GLES30.glLinkProgram(program);
        GLES30.glEnable(GLES30.GL_DEPTH_TEST);
        GLES30.glBlendFunc(GLES30.GL_SRC_ALPHA, GLES30.GL_ONE_MINUS_SRC_ALPHA);
        loadMissing();
    }

    private static int compiled(int kind, String source) {
        int shader = GLES30.glCreateShader(kind);
        GLES30.glShaderSource(shader, source);
        GLES30.glCompileShader(shader);
        return shader;
    }

    @Override
    public void onSurfaceChanged(GL10 unused, int across, int down) {
        width = across;
        height = down;
        GLES30.glViewport(0, 0, across, down);
    }

    @Override
    public void onDrawFrame(GL10 unused) {
        fly();
        look();
        GLES30.glClearColor(ground[0], ground[1], ground[2], 1);
        GLES30.glClear(GLES30.GL_COLOR_BUFFER_BIT | GLES30.GL_DEPTH_BUFFER_BIT);
        begin(false);
        for (Piece piece : pieces) {
            if (piece.paint[3] >= 1) {
                draw(piece, piece.paint);
            }
        }
        GLES30.glEnable(GLES30.GL_BLEND);
        GLES30.glDepthMask(false);
        for (Piece piece : pieces) {
            if (piece.paint[3] < 1) {
                draw(piece, piece.paint);
            }
        }
        GLES30.glDepthMask(true);
        GLES30.glDisable(GLES30.GL_BLEND);
    }

    private void fly() {
        if (!isFlying) {
            return;
        }
        float gap = Math.abs(aimed - distance);
        distance += (aimed - distance) * 0.14f;
        for (int axis = 0; axis < 3; axis++) {
            gap += Math.abs(aim[axis] - middle[axis]);
            middle[axis] += (aim[axis] - middle[axis]) * 0.14f;
        }
        isFlying = gap > 1;
        if (isFlying) {
            requestRender();
        }
    }

    private void look() {
        float[] lens = new float[16];
        float[] place = new float[16];
        float flat = (float) Math.cos(pitch) * distance;
        Matrix.perspectiveM(lens, 0, 32, (float) width / height, 10, 8000);
        Matrix.setLookAtM(place, 0, middle[0] + (float) Math.sin(yaw) * flat,
                middle[1] + (float) Math.sin(pitch) * distance,
                middle[2] + (float) Math.cos(yaw) * flat, middle[0], middle[1], middle[2], 0, 1, 0);
        Matrix.multiplyMM(whole, 0, lens, 0, place, 0);
    }

    private void begin(boolean isFlat) {
        GLES30.glUseProgram(program);
        GLES30.glUniformMatrix4fv(GLES30.glGetUniformLocation(program, "view"), 1, false, whole, 0);
        GLES30.glUniform1i(GLES30.glGetUniformLocation(program, "isFlat"), isFlat ? 1 : 0);
    }

    private void draw(Piece piece, float[] paint) {
        Mesh mesh = meshes.get(piece.name);
        if (mesh == null) {
            return;
        }
        GLES30.glUniform4fv(GLES30.glGetUniformLocation(program, "paint"), 1, paint, 0);
        GLES30.glUniform3fv(GLES30.glGetUniformLocation(program, "glow"), 1, piece.glow, 0);
        GLES30.glBindVertexArray(mesh.array);
        GLES30.glDrawElements(GLES30.GL_TRIANGLES, mesh.count, GLES30.GL_UNSIGNED_INT, 0);
    }

    private void point(int x, int y) {
        look();
        GLES30.glClearColor(0, 0, 0, 1);
        GLES30.glClear(GLES30.GL_COLOR_BUFFER_BIT | GLES30.GL_DEPTH_BUFFER_BIT);
        begin(true);
        for (int index = 0; index < pieces.size(); index++) {
            if (pieces.get(index).isTouchable) {
                int mark = index + 1;
                draw(pieces.get(index),
                        new float[] {(mark & 0xff) / 255f, (mark >> 8 & 0xff) / 255f, 0, 1});
            }
        }
        ByteBuffer seen = ByteBuffer.allocateDirect(4);
        GLES30.glReadPixels(x, height - y, 1, 1, GLES30.GL_RGBA, GLES30.GL_UNSIGNED_BYTE, seen);
        int mark = (seen.get(0) & 0xff) | (seen.get(1) & 0xff) << 8;
        String name = mark > 0 && mark <= pieces.size() ? pieces.get(mark - 1).name : "";
        post(() -> activity.point(getId(), name));
        requestRender();
    }

    @Override
    public boolean onTouchEvent(MotionEvent event) {
        getParent().requestDisallowInterceptTouchEvent(true);
        pinches.onTouchEvent(event);
        taps.onTouchEvent(event);
        float x = event.getX();
        float y = event.getY();
        boolean isMove = event.getActionMasked() == MotionEvent.ACTION_MOVE
                && event.getPointerCount() == 1;
        if (isMove && isTurning) {
            float across = (x - lastX) / getHeight() * 5;
            float down = (y - lastY) / getHeight() * 5;
            queueEvent(() -> {
                isFlying = false;
                yaw -= across;
                pitch = Math.max(-STEEPEST, Math.min(STEEPEST, pitch + down));
            });
            requestRender();
        }
        isTurning = event.getPointerCount() == 1;
        lastX = x;
        lastY = y;
        return true;
    }

    @Override
    protected void onAttachedToWindow() {
        loader = Executors.newSingleThreadExecutor();
        super.onAttachedToWindow();
    }

    @Override
    protected void onDetachedFromWindow() {
        super.onDetachedFromWindow();
        loader.shutdownNow();
    }

    private final class Taps extends GestureDetector.SimpleOnGestureListener {
        @Override
        public boolean onSingleTapUp(MotionEvent event) {
            int x = (int) event.getX();
            int y = (int) event.getY();
            queueEvent(() -> point(x, y));
            return true;
        }
    }

    private final class Pinches extends ScaleGestureDetector.SimpleOnScaleGestureListener {
        @Override
        public boolean onScale(ScaleGestureDetector detector) {
            float factor = detector.getScaleFactor();
            queueEvent(() -> {
                isFlying = false;
                distance = Math.max(180, Math.min(4000, distance / factor));
            });
            requestRender();
            return true;
        }
    }
}
