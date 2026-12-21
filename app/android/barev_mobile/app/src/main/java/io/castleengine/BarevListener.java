package io.castleengine;

import android.app.Notification;
import android.app.NotificationChannel;
import android.app.NotificationManager;
import android.app.PendingIntent;
import android.app.Service;
import android.content.Context;
import android.content.Intent;
import android.os.Build;
import android.os.FileObserver;
import android.os.IBinder;
import android.util.Log;
import java.io.File;

public final class BarevListener extends Service {
    static volatile boolean visible;
    static boolean listening;
    static Runnable onListeningChanged;
    private FileObserver events;
    private static final String STATUS = "connection", CHAT = "messages";

    static native void setNativeOwner(boolean activity, boolean active);

    private static void setListening(boolean active) {
        setNativeOwner(false, active);
        listening = active;
        if (onListeningChanged != null) onListeningChanged.run();
    }

    static void clear(Context context) {
        context.getSystemService(NotificationManager.class).cancel(2);
    }

    private Notification notice(String channel, String text) {
        Intent open = new Intent(this, MainActivity.class)
            .addFlags(Intent.FLAG_ACTIVITY_CLEAR_TOP | Intent.FLAG_ACTIVITY_SINGLE_TOP);
        Notification.Builder builder = Build.VERSION.SDK_INT >= 26
            ? new Notification.Builder(this, channel) : new Notification.Builder(this);
        return builder.setSmallIcon(android.R.drawable.stat_notify_chat)
            .setContentTitle("Barev").setContentText(text)
            .setContentIntent(PendingIntent.getActivity(this, 0, open, PendingIntent.FLAG_IMMUTABLE))
            .setOngoing(channel.equals(STATUS)).setAutoCancel(channel.equals(CHAT)).build();
    }

    @Override public void onCreate() {
        super.onCreate();
        NotificationManager manager = getSystemService(NotificationManager.class);
        if (Build.VERSION.SDK_INT >= 26) {
            manager.createNotificationChannel(new NotificationChannel(STATUS, "Connection",
                NotificationManager.IMPORTANCE_LOW));
            manager.createNotificationChannel(new NotificationChannel(CHAT, "Messages",
                NotificationManager.IMPORTANCE_DEFAULT));
        }
        try {
            startForeground(1, notice(STATUS, "Listening for messages"));
        } catch (IllegalStateException | SecurityException error) {
            Log.w("BarevListener", "Could not enter foreground", error);
            setListening(false);
            stopSelf();
            return;
        }
        // The Pascal worker signals committed arrivals without exposing message contents.
        events = new FileObserver(new File(getFilesDir(), "profile").getPath(), FileObserver.CLOSE_WRITE) {
            @Override public void onEvent(int event, String name) {
                if (!visible && "incoming".equals(name))
                    manager.notify(2, notice(CHAT, "New message"));
            }
        };
        events.startWatching();
        setListening(true);
    }
    @Override public int onStartCommand(Intent intent, int flags, int id) { return START_NOT_STICKY; }
    @Override public IBinder onBind(Intent intent) { return null; }
    @Override public void onDestroy() {
        if (events != null) events.stopWatching();
        setListening(false);
        super.onDestroy();
    }
}
