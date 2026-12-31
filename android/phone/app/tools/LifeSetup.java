package dev.ckg.orgphone;

import android.content.*;
import android.database.Cursor;
import android.net.Uri;
import android.os.*;
import java.io.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.Arrays;
import org.eclipse.jgit.api.Git;

/** Included exclusively in --setup APKs. No readback of the imported data.
 * Only the Android shell may import, and existing data is never replaced. */
public final class LifeSetup extends ContentProvider {
  private volatile String result="ready";
  private Path home,identity;
  @Override public boolean onCreate(){
    home=getContext().getFilesDir().toPath();
    identity=getContext().getNoBackupFilesDir().toPath().resolve("life.key");
    return true;
  }
  @Override public synchronized ParcelFileDescriptor openFile(Uri uri,String mode) throws FileNotFoundException {
    if(Binder.getCallingUid()!=2000)throw new SecurityException("ADB shell only");
    String path=uri.getPath();
    try{
      if("/status".equals(path) && "r".equals(mode)){
        ParcelFileDescriptor[] pipe=ParcelFileDescriptor.createPipe();
        try(OutputStream out=new ParcelFileDescriptor.AutoCloseOutputStream(pipe[1])){
          out.write(result.getBytes(StandardCharsets.US_ASCII));
        }
        return pipe[0];
      }
      if(!"w".equals(mode) || "busy".equals(result) || !("/identity".equals(path)
         || "/check".equals(path) || path.matches("/bundle/[a-f0-9]{40}")))
        throw new FileNotFoundException();
      ParcelFileDescriptor[] pipe=ParcelFileDescriptor.createPipe();
      result="busy";
      NotesGit.worker.execute(()->{
        try(InputStream in=new ParcelFileDescriptor.AutoCloseInputStream(pipe[0])){
          if("/identity".equals(path)){
            byte[] buf=new byte[8192];
            try{
              int n=0,count;
              while(n<buf.length && (count=in.read(buf,n,buf.length-n))>0)n+=count;
              if(n==0 || n==buf.length)throw new IOException();
              LifeSSH.importIdentity(identity,Arrays.copyOf(buf,n));
            }finally{Arrays.fill(buf,(byte)0);}
            result="identity-ok";
          }else if("/check".equals(path)){
            try(LifeSSH ssh=new LifeSSH(identity)){
              var refs=Git.lsRemoteRepository().setRemote(LifeGit.ORIGIN)
                .setTransportConfigCallback(ssh.transport()).setHeads(true).setTimeout(20).callAsMap();
              result="remote-"+refs.get(LifeGit.MAIN).getObjectId().name();
            }
          }else{
            String head=path.substring(8);
            Path temp=Files.createTempFile(getContext().getCacheDir().toPath(),"life-",".bundle");
            try{
              try(OutputStream out=Files.newOutputStream(temp)){
                byte[] b=new byte[65536];long size=0;int n;
                while((n=in.read(b))!=-1){
                  if((size+=n)>512L*1024*1024)throw new IOException("Bundle too large");
                  out.write(b,0,n);
                }
              }
              LifeGit.cloneBundle(temp.toFile(),home,head);
              result="checkout-"+head;
            }finally{Files.deleteIfExists(temp);}
          }
        }catch(Exception|LinkageError e){
          StringBuilder error=new StringBuilder("failed");
          for(Throwable t=e;t!=null && error.length()<400;t=t.getCause()){
            error.append(" ").append(t.getClass().getSimpleName());
            if(t.getStackTrace().length!=0)error.append("@").append(t.getStackTrace()[0]);
            if(t instanceof java.net.UnknownHostException)break;
          }
          result=error.toString();
        }
      });
      return pipe[1];
    }catch(IOException e){throw new FileNotFoundException("Import unavailable");}
  }
  public String getType(Uri u){return null;}
  public Cursor query(Uri u,String[] p,String s,String[] a,String o){throw new UnsupportedOperationException();}
  public Uri insert(Uri u,ContentValues v){throw new UnsupportedOperationException();}
  public int delete(Uri u,String s,String[] a){throw new UnsupportedOperationException();}
  public int update(Uri u,ContentValues v,String s,String[] a){throw new UnsupportedOperationException();}
}
