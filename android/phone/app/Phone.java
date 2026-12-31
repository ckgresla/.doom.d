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
    Files.deleteIfExists(home.resolve("diff.tmp"));
    try(DirectoryStream<Path> leftovers=Files.newDirectoryStream(home,"diff-[0-9]*")){
      for(Path file:leftovers)Files.deleteIfExists(file);
    }
    File[] commands=home.resolve("incoming").toFile().listFiles();
    if(commands!=null)for(File file:commands) if(file.getName().matches("[0-9]+")) Files.deleteIfExists(file.toPath());
    if((getApplicationInfo().flags & android.content.pm.ApplicationInfo.FLAG_DEBUGGABLE)==0){
      Files.deleteIfExists(home.resolve("phone/bench.el"));
      Files.deleteIfExists(home.resolve("phone/scroll-study.el"));
    }
    String version=getPackageCodePath();
    if(Files.exists(stamp) && new String(Files.readAllBytes(stamp), "UTF-8").equals(version)) return;
    android.content.SharedPreferences manifest=getSharedPreferences("bundledConfig", MODE_PRIVATE);
    android.content.SharedPreferences.Editor updates=manifest.edit();
    try(ZipFile zip=new ZipFile(version)){
      java.util.Enumeration<? extends ZipEntry> entries=zip.entries();
      while(entries.hasMoreElements()){
        ZipEntry item=entries.nextElement();
        String path=item.getName();
        if(!path.startsWith("assets/profile/") || item.isDirectory()) continue;
        Path dest=home.resolve(path.substring("assets/profile/".length())).normalize();
        if(!dest.startsWith(home)) throw new IOException("Bad destination");
        if(dest.startsWith(home.resolve("notes")) && Files.exists(dest)) continue;
        // Preserve edits made through SPC f p. Replace only our own original copy.
        boolean config=dest.startsWith(home.resolve(".doom.d"));
        if(config && Files.exists(dest)) {
          CRC32 installed=new CRC32();
          installed.update(Files.readAllBytes(dest));
          if(installed.getValue()!=manifest.getLong(path,-1)) continue;
        }
        Files.createDirectories(dest.getParent());
        Path tmp=Files.createTempFile(dest.getParent(),"install",".tmp");
        try(InputStream in=zip.getInputStream(item)){
          Files.copy(in,tmp,StandardCopyOption.REPLACE_EXISTING);
          Files.move(tmp,dest,StandardCopyOption.ATOMIC_MOVE,StandardCopyOption.REPLACE_EXISTING);
          if(config) updates.putLong(path,item.getCrc());
        } finally { Files.deleteIfExists(tmp); }
      }
    }
    updates.commit();
    Files.write(stamp,version.getBytes("UTF-8"));
  }
}
