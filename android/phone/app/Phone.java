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
    Files.deleteIfExists(home.resolve("book-request"));
    Files.deleteIfExists(home.resolve("diff.tmp"));
    try(DirectoryStream<Path> leftovers=Files.newDirectoryStream(home,"diff-[0-9]*")){
      for(Path file:leftovers)Files.deleteIfExists(file);
    }
    File[] commands=home.resolve("incoming").toFile().listFiles();
    if(commands!=null)for(File file:commands) if(file.getName().matches("[0-9]+")) Files.deleteIfExists(file.toPath());
    if((getApplicationInfo().flags & android.content.pm.ApplicationInfo.FLAG_DEBUGGABLE)==0){
      Files.deleteIfExists(home.resolve("phone/bench.el"));
      Files.deleteIfExists(home.resolve("phone/scroll-study.el"));
      Files.deleteIfExists(home.resolve("phone/ui-audit.el"));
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
    directoryGlyph(home.resolve("phone/folder.png"),true);
    directoryGlyph(home.resolve("phone/page.png"),false);
    for(String glyph:new String[]{"note","project","history","bookmark"})
      dashboardGlyph(home.resolve("phone/"+glyph+".png"),glyph);
    updates.commit();
    Files.write(stamp,version.getBytes("UTF-8"));
  }

  // A transparent 44dp canvas gives Dired rows a consistent touch height.
  private void directoryGlyph(Path path,boolean folder) throws IOException {
    float d=getResources().getDisplayMetrics().density;
    android.graphics.Bitmap bitmap=android.graphics.Bitmap.createBitmap(
      Math.round(30*d),Math.round(44*d),android.graphics.Bitmap.Config.ARGB_8888);
    android.graphics.Canvas canvas=new android.graphics.Canvas(bitmap);
    canvas.scale(d,d);
    android.graphics.Paint ink=new android.graphics.Paint(android.graphics.Paint.ANTI_ALIAS_FLAG);
    ink.setColor(folder?0xff739ccb:0xff8c929e);
    ink.setStyle(android.graphics.Paint.Style.STROKE);
    ink.setStrokeJoin(android.graphics.Paint.Join.ROUND);
    ink.setStrokeWidth(1.55f);
    android.graphics.Path lines=new android.graphics.Path();
    if(folder){
      lines.moveTo(1,16);lines.lineTo(8,16);lines.lineTo(10.5f,18);lines.lineTo(19,18);
      lines.lineTo(19,29);lines.lineTo(1,29);
    }else{
      lines.moveTo(3,13); lines.lineTo(12,13);lines.lineTo(17,18);
      lines.lineTo(17,31);lines.lineTo(3,31);
      canvas.drawLine(12,13,12,18,ink);canvas.drawLine(12,18,17,18,ink);
    }
    lines.close(); ink.setPathEffect(new android.graphics.CornerPathEffect(1.8f));
    canvas.drawPath(lines,ink);
    try(OutputStream out=Files.newOutputStream(path)){
      bitmap.compress(android.graphics.Bitmap.CompressFormat.PNG,100,out);
    }
  }

  // Transparent margins are part of the Emacs button, including its hit area.
  private void dashboardGlyph(Path path,String glyph) throws IOException {
    float d=getResources().getDisplayMetrics().density;
    android.graphics.Bitmap bitmap=android.graphics.Bitmap.createBitmap(
      Math.round(34*d),Math.round(52*d),android.graphics.Bitmap.Config.ARGB_8888);
    android.graphics.Canvas c=new android.graphics.Canvas(bitmap);
    c.scale(d,d);c.translate(11,26);
    android.graphics.Paint pen=new android.graphics.Paint(android.graphics.Paint.ANTI_ALIAS_FLAG);
    pen.setColor(0xff848d99);pen.setStrokeWidth(1.65f);
    pen.setStyle(android.graphics.Paint.Style.STROKE);
    pen.setStrokeCap(android.graphics.Paint.Cap.ROUND);
    pen.setStrokeJoin(android.graphics.Paint.Join.ROUND);
    switch(glyph){
      case "note":
        c.drawRoundRect(-7,-9,7,9,2,2,pen);
        c.drawLine(-3,-3,3,-3,pen);c.drawLine(-3,1,1,1,pen);break;
      case "project":
        c.drawCircle(-1.5f,-1.5f,6.8f,pen);c.drawLine(3.5f,3.5f,9,9,pen);break;
      case "history":
        c.drawCircle(0,0,8.5f,pen);c.drawLine(0,-4.5f,0,0,pen);c.drawLine(0,0,3.5f,2,pen);break;
      case "bookmark":
        android.graphics.Path shape=new android.graphics.Path();
        shape.moveTo(-6.5f,9);shape.lineTo(-6.5f,-7);shape.quadTo(-6.5f,-9,-4.5f,-9);
        shape.lineTo(4.5f,-9);shape.quadTo(6.5f,-9,6.5f,-7);shape.lineTo(6.5f,9);
        shape.lineTo(0,4.5f);shape.close();c.drawPath(shape,pen);break;
    }
    try(OutputStream out=Files.newOutputStream(path)){
      bitmap.compress(android.graphics.Bitmap.CompressFormat.PNG,100,out);
    }finally{bitmap.recycle();}
  }
}
