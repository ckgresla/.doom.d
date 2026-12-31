package dev.ckg.orgphone;
import android.app.Application;
import android.content.Context;
import java.io.*;
import java.nio.file.*;
import java.util.zip.*;

public final class Phone extends Application {
  public void onCreate() {
    super.onCreate();
    try {
      Class.forName("org.gnu.emacs.EmacsNative").getMethod("setupSystemThread").invoke(null);
      // Public apkFileName and findDumpFile names in this exact R8 runtime (pinned by build.py).
      Class<?> app = Class.forName("org.gnu.emacs.EmacsApplication");
      app.getField("b").set(null, getPackageCodePath());
      app.getMethod("a",Context.class).invoke(null,this);
      provision();
      registerActivityLifecycleCallbacks(new Chrome.Lifecycle(this));
    } catch (Exception e) { throw new IllegalStateException("Editor startup",e); }
  }
  private void provision() throws IOException {
    Path home=getFilesDir().toPath(), stamp=home.resolve(".phone-version");
    // A process restart must never replay a stale tap or show stale note metadata.
    Files.deleteIfExists(home.resolve("editor-state"));
    File[] commands=home.resolve("incoming").toFile().listFiles();
    if(commands!=null)for(File file:commands) if(file.getName().matches("[0-9]+")) Files.deleteIfExists(file.toPath());
    if((getApplicationInfo().flags & android.content.pm.ApplicationInfo.FLAG_DEBUGGABLE)==0){
      Files.deleteIfExists(home.resolve("phone/bench.el"));
      Files.deleteIfExists(home.resolve("phone/scroll-study.el"));
    }
    String version=getPackageCodePath();
    if(Files.exists(stamp) && new String(Files.readAllBytes(stamp), "UTF-8").equals(version)) return;
    try(ZipFile zip=new ZipFile(version)){
      java.util.Enumeration<? extends ZipEntry> entries=zip.entries();
      while(entries.hasMoreElements()){
        ZipEntry item=entries.nextElement();
        String path=item.getName();
        if(!path.startsWith("assets/profile/") || item.isDirectory()) continue;
        Path dest=home.resolve(path.substring("assets/profile/".length())).normalize();
        if(!dest.startsWith(home)) throw new IOException("Bad destination");
        if(dest.startsWith(home.resolve("notes")) && Files.exists(dest)) continue;
        Files.createDirectories(dest.getParent());
        Path tmp=Files.createTempFile(dest.getParent(),"install",".tmp");
        try(InputStream in=zip.getInputStream(item)){
          Files.copy(in,tmp,StandardCopyOption.REPLACE_EXISTING);
          Files.move(tmp,dest,StandardCopyOption.ATOMIC_MOVE,StandardCopyOption.REPLACE_EXISTING);
        } finally { Files.deleteIfExists(tmp); }
      }
    }
    Files.write(stamp,version.getBytes("UTF-8"));
  }
}
