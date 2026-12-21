package io.castleengine;

import android.Manifest;
import android.app.Activity;
import android.content.ActivityNotFoundException;
import android.content.ClipData;
import android.content.ClipboardManager;
import android.content.ContentResolver;
import android.content.ContentValues;
import android.content.Context;
import android.content.Intent;
import android.content.SharedPreferences;
import android.content.pm.PackageManager;
import android.net.Uri;
import android.os.Build;
import android.os.Environment;
import android.provider.MediaStore;
import android.util.Log;
import android.view.View;
import android.widget.Toast;
import androidx.core.content.FileProvider;
import androidx.core.graphics.Insets;
import androidx.core.view.ViewCompat;
import androidx.core.view.WindowInsetsCompat;
import java.net.Inet6Address;
import java.net.InetAddress;
import java.net.NetworkInterface;
import java.net.SocketException;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.File;
import java.io.FileInputStream;
import java.io.FileOutputStream;

public final class ServiceBarev extends ServiceAbstract {
    private static final int REQUEST_SAVE_FILE = 4733;
    private static final int REQUEST_PICK_PICTURE = 4732;
    private static final int REQUEST_OPEN_BACKUP = 4734;
    private static final int REQUEST_SAVE_BACKUP = 4735;
    private static final int REQUEST_SAVE_QR = 4736;
    private static final int REQUEST_PICK_QR = 4737;
    private static final int REQUEST_CAPTURE_QR = 4738;
    private static final String LISTEN_IN_BACKGROUND = "listen_in_background";
    private File exportSource;
    private File qrCameraFile;
    private File pictureSource;
    private String pictureName, pictureMime;
    private int exportRequestCode;
    private boolean startingListener;
    private final Runnable listenerChanged = () -> {
        startingListener = false;
        reportBackgroundListening();
    };
    public ServiceBarev(MainActivity activity) { super(activity); }
    @Override public String getName() { return "barev_mobile"; }

    @Override public void onCreate() {
        super.onCreate();
        BarevListener.setNativeOwner(true, true);
        /* This service is created after ServiceMiscellaneous, so this listener
           replaces its system-bar listener with the same reporting plus the
           on-screen keyboard inset. The application draws edge-to-edge, so the
           keyboard must be reserved by the game UI instead of resizing the view. */
        View decor = getActivity().getWindow().getDecorView();
        ViewCompat.setOnApplyWindowInsetsListener(decor, (view, insets) -> {
            // Transient navigation buttons can overlay the app even in immersive mode.
            Insets bars = insets.getInsetsIgnoringVisibility(
                WindowInsetsCompat.Type.systemBars() | WindowInsetsCompat.Type.displayCutout());
            int keyboard = insets.getInsets(WindowInsetsCompat.Type.ime()).bottom;
            messageSend(new String[]{"safe-borders",
                Integer.toString(bars.top),
                Integer.toString(bars.right),
                Integer.toString(bars.bottom),
                Integer.toString(bars.left)
            });
            messageSend(new String[]{"keyboard-inset", Integer.toString(keyboard)});
            return WindowInsetsCompat.CONSUMED;
        });
    }

    private String address() {
        try {
            for (NetworkInterface nic : Collections.list(NetworkInterface.getNetworkInterfaces())) {
                for (InetAddress ip : Collections.list(nic.getInetAddresses())) {
                    if (ip instanceof Inet6Address && (ip.getAddress()[0] & 0xfe) == 2)
                        return ip.getHostAddress().split("%")[0];
                }
            }
        } catch (SocketException | SecurityException ignored) { }
        return "";
    }

    private SharedPreferences preferences() {
        return getActivity().getSharedPreferences("barev", Context.MODE_PRIVATE);
    }

    private Intent listenerIntent() {
        return new Intent(getActivity(), BarevListener.class);
    }

    private void reportBackgroundListening() {
        String state = "off";
        if (preferences().getBoolean(LISTEN_IN_BACKGROUND, false)) {
            if (BarevListener.listening) state = "listening";
            else state = startingListener ? "starting" : "stopped";
        }
        messageSend(new String[]{"barev-background-state", state});
    }

    private void startBackgroundListening() {
        try {
            Activity activity = getActivity();
            if (Build.VERSION.SDK_INT >= 26)
                startingListener = activity.startForegroundService(listenerIntent()) != null;
            else startingListener = activity.startService(listenerIntent()) != null;
        } catch (IllegalStateException | SecurityException error) {
            startingListener = false;
            Log.w("ServiceBarev", "Could not start background listening", error);
        }
    }

    private byte[] readImage(Uri uri) throws IOException {
        ByteArrayOutputStream output = new ByteArrayOutputStream();
        try (InputStream input = getActivity().getContentResolver().openInputStream(uri)) {
            if (input == null) throw new IOException();
            byte[] buffer = new byte[16384];
            int count;
            while ((count = input.read(buffer)) != -1) {
                if (output.size() + count > 16 * 1024 * 1024) throw new IOException();
                output.write(buffer, 0, count);
            }
        }
        return output.toByteArray();
    }

    private void pasteText(String request) {
        CharSequence text = null;
        try {
            ClipData clip = getActivity().getSystemService(ClipboardManager.class).getPrimaryClip();
            if (clip != null && clip.getItemCount() > 0) text = clip.getItemAt(0).getText();
        } catch (SecurityException denied) {
            Toast.makeText(getActivity(), "Clipboard access denied", Toast.LENGTH_SHORT).show();
            return;
        }
        if (text != null && text.length() > 4096) {
            Toast.makeText(getActivity(), "Text is too long to paste", Toast.LENGTH_SHORT).show();
            return;
        }
        // Keep clipboard text out of the delimiter-separated command string.
        messageSend(new String[]{"barev-paste-result", request},
                text == null ? null : text.toString().getBytes(StandardCharsets.UTF_8));
    }

    private void sendQRImage(byte[] data) {
        getActivity().runOnUiThread(() -> messageSend(new String[]{"barev-qr-image"}, data));
    }

    private void deleteQRFile() {
        if (qrCameraFile != null) {
            qrCameraFile.delete();
            qrCameraFile = null;
        }
    }

    private void deleteTemporaryOutputs() {
        File profile = new File(getActivity().getFilesDir(), "profile");
        new File(profile, "backup-export.barev").delete();
        new File(profile, "backup-export.barev.tmp").delete();
        new File(profile, "identity-qr.png").delete();
        new File(profile, "identity-qr.png.tmp").delete();
        new File(profile, "picture-export.png").delete();
        new File(profile, "picture-export.jpg").delete();
    }

    private void savePicture(String name, File source, String mime) {
        String extension = mime.equals("image/png") ? ".png" : ".jpg";
        if (!(mime.equals("image/png") || mime.equals("image/jpeg")) ||
                !new File(getActivity().getFilesDir(), "profile/picture-export" + extension).equals(source) ||
                !source.isFile() || !name.equals(new File(name).getName()) || !name.endsWith(extension)) {
            messageSend(new String[]{"barev-picture-save", "error"});
            return;
        }
        pictureSource = source;
        pictureName = name;
        pictureMime = mime;
        if (Build.VERSION.SDK_INT < 29)
            getActivity().requestPermission(Manifest.permission.WRITE_EXTERNAL_STORAGE);
        else
            writePicture();
    }

    @Override public void onPermissionResult(String permission, boolean granted) {
        if (!Manifest.permission.WRITE_EXTERNAL_STORAGE.equals(permission) || pictureSource == null) return;
        if (granted) {
            writePicture();
        } else {
            pictureSource.delete();
            pictureSource = null;
            messageSend(new String[]{"barev-picture-save", "cancelled"});
        }
    }

    private void writePicture() {
        File source = pictureSource;
        String name = pictureName;
        String mime = pictureMime;
        pictureSource = null;
        ContentResolver resolver = getActivity().getContentResolver();
        new Thread(() -> {
            Uri uri = null;
            String result = "error";
            try {
                ContentValues values = new ContentValues();
                values.put(MediaStore.Images.Media.DISPLAY_NAME, name);
                values.put(MediaStore.Images.Media.MIME_TYPE, mime);
                if (Build.VERSION.SDK_INT >= 29) {
                    values.put(MediaStore.Images.Media.RELATIVE_PATH, Environment.DIRECTORY_PICTURES + "/Barev");
                    values.put(MediaStore.Images.Media.IS_PENDING, 1);
                } else {
                    File directory = new File(Environment.getExternalStoragePublicDirectory(
                            Environment.DIRECTORY_PICTURES), "Barev");
                    if (!directory.isDirectory() && !directory.mkdirs()) throw new IOException();
                    File target = new File(directory, name);
                    if (target.exists()) throw new IOException();
                    values.put(MediaStore.Images.Media.DATA, target.getAbsolutePath());
                }
                uri = resolver.insert(MediaStore.Images.Media.EXTERNAL_CONTENT_URI, values);
                if (uri == null) throw new IOException();
                try (InputStream input = new FileInputStream(source);
                     OutputStream output = resolver.openOutputStream(uri)) {
                    if (output == null) throw new IOException();
                    byte[] buffer = new byte[32768];
                    int count;
                    while ((count = input.read(buffer)) != -1) output.write(buffer, 0, count);
                }
                if (Build.VERSION.SDK_INT >= 29) {
                    values.clear();
                    values.put(MediaStore.Images.Media.IS_PENDING, 0);
                    if (resolver.update(uri, values, null, null) != 1) throw new IOException();
                }
                result = "saved";
            } catch (IOException | RuntimeException error) {
                if (uri != null) {
                    try { resolver.delete(uri, null, null); } catch (RuntimeException ignored) { }
                }
            } finally {
                source.delete();
                messageSendFromThread(new String[]{"barev-picture-save", result});
            }
        }).start();
    }

    @Override public boolean messageReceived(String[] p) {
        Activity activity = getActivity();
        switch (p[0]) {
            case "barev-save-picture":
                savePicture(p[1], new File(p[2]), p[3]);
                return true;
            case "barev-save":
                if (p.length != 3) return true;
                File source = new File(p[2]);
                if (!new File(activity.getFilesDir(), "profile/downloads").equals(source.getParentFile()) ||
                        !source.isFile() || !source.getName().endsWith(".file")) {
                    messageSend(new String[]{"barev-file-error"});
                    return true;
                }
                exportSource = source;
                exportRequestCode = REQUEST_SAVE_FILE;
                Intent save = new Intent(Intent.ACTION_CREATE_DOCUMENT);
                save.addCategory(Intent.CATEGORY_OPENABLE);
                save.setType("application/octet-stream");
                save.putExtra(Intent.EXTRA_TITLE, p[1]);
                activity.startActivityForResult(save, REQUEST_SAVE_FILE);
                return true;
            case "barev-save-backup":
                if (p.length != 3) return true;
                source = new File(p[2]);
                if (!new File(activity.getFilesDir(), "profile/backup-export.barev").equals(source) ||
                        !source.isFile()) {
                    messageSend(new String[]{"barev-backup-save-error"});
                    return true;
                }
                exportSource = source;
                exportRequestCode = REQUEST_SAVE_BACKUP;
                save = new Intent(Intent.ACTION_CREATE_DOCUMENT);
                save.addCategory(Intent.CATEGORY_OPENABLE);
                save.setType("application/octet-stream");
                save.putExtra(Intent.EXTRA_TITLE, p[1]);
                activity.startActivityForResult(save, REQUEST_SAVE_BACKUP);
                return true;
            case "barev-save-qr":
                if (p.length != 3) return true;
                source = new File(p[2]);
                if (!new File(activity.getFilesDir(), "profile/identity-qr.png").equals(source) ||
                        !source.isFile()) {
                    messageSend(new String[]{"barev-qr-save-error"});
                    return true;
                }
                exportSource = source;
                exportRequestCode = REQUEST_SAVE_QR;
                save = new Intent(Intent.ACTION_CREATE_DOCUMENT);
                save.addCategory(Intent.CATEGORY_OPENABLE);
                save.setType("image/png");
                save.putExtra(Intent.EXTRA_TITLE, p[1]);
                activity.startActivityForResult(save, REQUEST_SAVE_QR);
                return true;
            case "barev-open-backup":
                Intent backup = new Intent(Intent.ACTION_OPEN_DOCUMENT);
                backup.addCategory(Intent.CATEGORY_OPENABLE);
                backup.setType("*/*");
                activity.startActivityForResult(backup, REQUEST_OPEN_BACKUP);
                return true;
            case "barev-pick":
                Intent pick = new Intent(Intent.ACTION_OPEN_DOCUMENT);
                pick.addCategory(Intent.CATEGORY_OPENABLE);
                pick.setType("image/*");
                pick.putExtra(Intent.EXTRA_MIME_TYPES, new String[]{"image/png", "image/jpeg"});
                activity.startActivityForResult(pick, REQUEST_PICK_PICTURE);
                return true;
            case "barev-scan-qr-image":
                Intent qrPick = new Intent(Intent.ACTION_OPEN_DOCUMENT);
                qrPick.addCategory(Intent.CATEGORY_OPENABLE);
                qrPick.setType("image/*");
                qrPick.putExtra(Intent.EXTRA_MIME_TYPES, new String[]{"image/png", "image/jpeg"});
                activity.startActivityForResult(qrPick, REQUEST_PICK_QR);
                return true;
            case "barev-scan-qr-camera":
                try {
                    deleteQRFile();
                    File directory = new File(activity.getCacheDir(), "barev-camera");
                    if (!directory.isDirectory() && !directory.mkdirs()) throw new IOException();
                    qrCameraFile = new File(directory, "contact-qr.jpg");
                    if (qrCameraFile.exists() && !qrCameraFile.delete()) throw new IOException();
                    Uri photo = FileProvider.getUriForFile(activity,
                            activity.getPackageName() + ".barev.fileprovider", qrCameraFile);
                    Intent camera = new Intent(MediaStore.ACTION_IMAGE_CAPTURE);
                    camera.putExtra(MediaStore.EXTRA_OUTPUT, photo);
                    camera.setClipData(ClipData.newRawUri("Barev contact QR", photo));
                    camera.addFlags(Intent.FLAG_GRANT_READ_URI_PERMISSION |
                            Intent.FLAG_GRANT_WRITE_URI_PERMISSION);
                    activity.startActivityForResult(camera, REQUEST_CAPTURE_QR);
                } catch (ActivityNotFoundException | IllegalArgumentException | IOException error) {
                    deleteQRFile();
                    messageSend(new String[]{"barev-qr-error"});
                }
                return true;
            case "barev-address":
                messageSend(new String[]{"barev-host", address(), p[1]});
                return true;
            case "barev-paste":
                pasteText(p[1]);
                return true;
            case "barev-paste-error":
                Toast.makeText(activity, p[1], Toast.LENGTH_SHORT).show();
                return true;
            case "barev-copy":
                activity.getSystemService(ClipboardManager.class)
                    .setPrimaryClip(ClipData.newPlainText("Barev", p[1]));
                if (Build.VERSION.SDK_INT < 33)
                    Toast.makeText(activity, "Copied", Toast.LENGTH_SHORT).show();
                return true;
            case "barev-background-query":
                reportBackgroundListening();
                return true;
            case "barev-background":
                boolean enabled = p[1].equals("on");
                preferences().edit().putBoolean(LISTEN_IN_BACKGROUND, enabled).apply();
                if (enabled) {
                    startBackgroundListening();
                    if (Build.VERSION.SDK_INT >= 33 && activity.checkSelfPermission(
                            "android.permission.POST_NOTIFICATIONS") != PackageManager.PERMISSION_GRANTED)
                        activity.requestPermissions(new String[]{"android.permission.POST_NOTIFICATIONS"}, 4731);
                } else {
                    startingListener = false;
                    activity.stopService(listenerIntent());
                }
                reportBackgroundListening();
                return true;
            default:
                return false;
        }
    }

    @Override public void onActivityResult(int requestCode, int resultCode, Intent intent) {
        if (requestCode == REQUEST_OPEN_BACKUP) {
            File target = new File(getActivity().getCacheDir(), "barev-backup-input");
            if (resultCode != Activity.RESULT_OK || intent == null || intent.getData() == null) {
                target.delete();
                messageSend(new String[]{"barev-backup-open-cancelled"});
                return;
            }
            new Thread(() -> {
                try {
                    if (target.exists() && !target.delete()) throw new IOException();
                    try (InputStream input = getActivity().getContentResolver().openInputStream(intent.getData());
                         OutputStream output = new FileOutputStream(target)) {
                        if (input == null) throw new IOException();
                        byte[] buffer = new byte[32768];
                        int count;
                        long total = 0;
                        while ((count = input.read(buffer)) != -1) {
                            total += count;
                            if (total > 2L * 1024 * 1024 * 1024) throw new IOException();
                            output.write(buffer, 0, count);
                        }
                    }
                    messageSendFromThread(new String[]{"barev-backup-opened", target.getAbsolutePath()});
                } catch (IOException | RuntimeException error) {
                    target.delete();
                    messageSendFromThread(new String[]{"barev-backup-open-error"});
                }
            }).start();
            return;
        }
        if (requestCode == REQUEST_PICK_QR) {
            if (resultCode != Activity.RESULT_OK || intent == null || intent.getData() == null) {
                messageSend(new String[]{"barev-qr-cancelled"});
                return;
            }
            new Thread(() -> {
                try {
                    byte[] data = readImage(intent.getData());
                    sendQRImage(data);
                } catch (IOException | RuntimeException error) {
                    messageSendFromThread(new String[]{"barev-qr-error"});
                }
            }).start();
            return;
        }
        if (requestCode == REQUEST_CAPTURE_QR) {
            File source = qrCameraFile;
            qrCameraFile = null;
            if (resultCode != Activity.RESULT_OK || source == null || !source.isFile() ||
                    source.length() == 0) {
                if (source != null) source.delete();
                messageSend(new String[]{"barev-qr-cancelled"});
                return;
            }
            new Thread(() -> {
                try {
                    byte[] data = readImage(Uri.fromFile(source));
                    sendQRImage(data);
                } catch (IOException | RuntimeException error) {
                    messageSendFromThread(new String[]{"barev-qr-error"});
                } finally {
                    source.delete();
                }
            }).start();
            return;
        }
        if (requestCode == REQUEST_SAVE_FILE || requestCode == REQUEST_SAVE_BACKUP ||
                requestCode == REQUEST_SAVE_QR) {
            File source = exportSource;
            exportSource = null;
            int currentRequestCode = exportRequestCode;
            if (resultCode != Activity.RESULT_OK || intent == null || intent.getData() == null) {
                if (currentRequestCode == REQUEST_SAVE_BACKUP)
                    messageSend(new String[]{"barev-backup-save-cancelled"});
                else if (currentRequestCode == REQUEST_SAVE_QR)
                    messageSend(new String[]{"barev-qr-save-cancelled"});
                return;
            }
            if (source == null) {
                if (currentRequestCode == REQUEST_SAVE_BACKUP)
                    messageSend(new String[]{"barev-backup-save-error"});
                else if (currentRequestCode == REQUEST_SAVE_QR)
                    messageSend(new String[]{"barev-qr-save-error"});
                else
                    messageSend(new String[]{"barev-file-error"});
                return;
            }
            new Thread(() -> {
                try {
                    try (InputStream input = new FileInputStream(source);
                         OutputStream output = getActivity().getContentResolver().openOutputStream(intent.getData(), "wt")) {
                        if (output == null) throw new IOException();
                        byte[] buffer = new byte[32768];
                        int count;
                        while ((count = input.read(buffer)) != -1) output.write(buffer, 0, count);
                    }
                    if (currentRequestCode == REQUEST_SAVE_BACKUP)
                        messageSendFromThread(new String[]{"barev-backup-saved"});
                    else if (currentRequestCode == REQUEST_SAVE_QR)
                        messageSendFromThread(new String[]{"barev-qr-saved"});
                    else
                        messageSendFromThread(new String[]{"barev-file-saved"});
                } catch (IOException | RuntimeException error) {
                    if (currentRequestCode == REQUEST_SAVE_BACKUP)
                        messageSendFromThread(new String[]{"barev-backup-save-error"});
                    else if (currentRequestCode == REQUEST_SAVE_QR)
                        messageSendFromThread(new String[]{"barev-qr-save-error"});
                    else
                        messageSendFromThread(new String[]{"barev-file-error"});
                }
            }).start();
            return;
        }
        if (requestCode != REQUEST_PICK_PICTURE || resultCode != Activity.RESULT_OK ||
                intent == null || intent.getData() == null) return;
        new Thread(() -> {
            try {
                messageSendFromThread(new String[]{"barev-picture"}, readImage(intent.getData()));
            } catch (IOException | RuntimeException error) {
                messageSendFromThread(new String[]{"barev-picture"});
            }
        }).start();
    }

    @Override public void onResume() {
        BarevListener.visible = true;
        BarevListener.onListeningChanged = listenerChanged;
        BarevListener.clear(getActivity());
        startingListener = false;
        if (preferences().getBoolean(LISTEN_IN_BACKGROUND, false) && !BarevListener.listening)
            startBackgroundListening();
        reportBackgroundListening();
    }
    @Override public void onPause() {
        BarevListener.visible = false;
        if (BarevListener.onListeningChanged == listenerChanged)
            BarevListener.onListeningChanged = null;
    }
    @Override public void onDestroy() {
        BarevListener.setNativeOwner(true, false);
        deleteQRFile();
        new File(getActivity().getCacheDir(), "barev-backup-input").delete();
        deleteTemporaryOutputs();
    }
}
