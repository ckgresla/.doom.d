package dev.ckg.orgphone;

import android.graphics.Bitmap;
import android.net.Uri;
import android.view.*;
import android.webkit.*;
import java.io.*;
import java.nio.charset.StandardCharsets;
import java.util.*;
import java.util.zip.*;
import org.jsoup.Jsoup;
import org.jsoup.nodes.Element;
import org.jsoup.parser.Parser;
import org.jsoup.safety.*;

/** Reflow the complete EPUB spine into one offline, script-free document. */
final class BookEpub extends WebView implements Books.Document {
  final Books host;
  final File book;
  final String root="https://reader.invalid/";
  final List<String> sections=new ArrayList<>();
  final Map<String,String> images=new HashMap<>();
  final double start;
  volatile boolean closed;
  volatile byte[] content;
  boolean ready;
  int fontSize;
  BookEpub(Books a,File file,double place){
    super(a);host=a;book=file;start=place;
    setBackgroundColor(a.paper);setVerticalScrollBarEnabled(false);
    WebSettings cfg=getSettings();
    cfg.setAllowFileAccess(false);cfg.setAllowContentAccess(false);cfg.setBlockNetworkLoads(true);
    cfg.setJavaScriptEnabled(false);cfg.setCacheMode(WebSettings.LOAD_NO_CACHE);
    cfg.setBuiltInZoomControls(false);cfg.setDisplayZoomControls(false);
    cfg.setTextZoom(fontSize=a.prefs.getInt("bookSize",110));
    setWebViewClient(new WebViewClient(){
      public boolean shouldOverrideUrlLoading(WebView v,WebResourceRequest r){
        return !r.getUrl().toString().startsWith(root+"text#");
      }
      public WebResourceResponse shouldInterceptRequest(WebView v,WebResourceRequest r){
        String key=r.getUrl().toString();
        if(key.equals(root+"text")&&content!=null)
          return new WebResourceResponse("text/html","UTF-8",new ByteArrayInputStream(content));
        String path=images.get(key);
        if(path!=null&&!closed)try(ZipFile zip=new ZipFile(book)){
          return new WebResourceResponse("image/"+(path.toLowerCase(Locale.ROOT).endsWith("png")?"png":"jpeg"),null,
            new ByteArrayInputStream(read(zip,path,12<<20)));
        }catch(IOException ignored){}
        return new WebResourceResponse("text/plain","UTF-8",new ByteArrayInputStream(new byte[0]));
      }
      public void onPageFinished(WebView v,String url){
        if(!ready&&!closed)postVisualStateCallback(1,new VisualStateCallback(){
          public void onComplete(long id){if(!closed){ready=true;jump(start);progress();}}
        });
      }
    });
    setFindListener((active,n,done)->{if(!closed)a.count.setText((n==0?0:active+1)+"/"+n+(done?"":"…"));});
    a.worker.execute(()->{
      try{
        content=render();
        a.ui.post(()->{if(!closed)loadUrl(root+"text");});
      }catch(Exception|OutOfMemoryError e){a.ui.post(()->{if(!closed)a.status.setText("Unreadable EPUB");});}
    });
  }
  static byte[] read(ZipFile zip,String path,int max)throws IOException{
    ZipEntry entry=zip.getEntry(path);
    if(entry==null||entry.getSize()>max)throw new IOException();
    try(InputStream in=zip.getInputStream(entry);ByteArrayOutputStream out=new ByteArrayOutputStream()){
      byte[] bytes=new byte[16384];int n;
      while((n=in.read(bytes))!=-1){if(n+out.size()>max)throw new IOException();out.write(bytes,0,n);}
      return out.toByteArray();
    }
  }
  String xml(ZipFile zip,String path)throws IOException{
    return new String(read(zip,path,2<<20),StandardCharsets.UTF_8);
  }
  String resolve(String file,String href){
    if(href.contains(":")||href.startsWith("/"))return "";
    String base=file.substring(0,file.lastIndexOf('/')+1);
    return new File("/"+base+Uri.decode(href.split("#",-1)[0])).toPath().normalize().toString().substring(1);
  }
  byte[] render()throws IOException{
    try(ZipFile zip=new ZipFile(book)){
      String opf=Jsoup.parse(xml(zip,"META-INF/container.xml"),"",Parser.xmlParser()).selectFirst("rootfile").attr("full-path");
      org.jsoup.nodes.Document pkg=Jsoup.parse(xml(zip,opf),"",Parser.xmlParser());
      Map<String,String> manifest=new HashMap<>();
      for(Element item:pkg.select("item"))manifest.put(item.id(),resolve(opf,item.attr("href")));
      String face=new String[]{"serif","sans-serif","monospace"}[host.prefs.getInt("face",0)];
      String line=new String[]{"1.35","1.6","1.9"}[host.prefs.getInt("leading",1)];
      String margin=new String[]{"4%","7%","11%"}[host.prefs.getInt("margin",1)];
      StringBuilder out=new StringBuilder("<!doctype html><meta charset=utf-8><meta name=viewport content='width=device-width,initial-scale=1'>"+
        "<meta http-equiv='Content-Security-Policy' content=\"default-src 'none'; img-src https://reader.invalid; style-src 'unsafe-inline'\">"+
        "<style>body{margin:0 "+margin+";font:18px/"+line+" "+face+";overflow-wrap:anywhere;"+
        (host.dark?"background:#18181b;color:#eeeef0":"background:#fcfcfd;color:#202124")+
        "}section{max-width:36em;margin:auto;padding:1em 0}img{display:block;max-width:100%;height:auto;margin:1em auto}"+
        "h1,h2,h3{line-height:1.2;letter-spacing:-.02em}h1{font-size:1.55em}h2{font-size:1.32em}p{margin:.75em 0}"+
        "blockquote{margin:1em;border-left:3px solid #8278b8;padding-left:1em}pre{white-space:pre-wrap}table{max-width:100%;font-size:.85em}</style>");
      Safelist rules=Safelist.none().addTags("p","span","em","strong","b","i","br","hr","div","ol","ul","li","small",
        "sub","sup","pre","code","blockquote","h1","h2","h3","h4","h5","h6","table","thead","th","tbody","tr","td","img","figure","figcaption")
        .addAttributes("img","src","alt","loading");
      Cleaner clean=new Cleaner(rules);
      int budget=20<<20;
      for(Element item:pkg.select("itemref")){
        if(closed||sections.size()>=3000)throw new IOException();
        String path=manifest.get(item.attr("idref"));if(path==null)continue;
        String source=xml(zip,path);budget-=source.length();if(budget<0)throw new IOException();
        org.jsoup.nodes.Document doc=Jsoup.parse(source);
        for(Element img:doc.select("img")){
          String key=root+"image/"+images.size(),file=resolve(path,img.attr("src"));
          if(file.toLowerCase(Locale.ROOT).matches(".*[.](png|jpe?g|gif|webp)")){
            images.put(key,file);img.attr("src",key).attr("loading","lazy");
          }else img.remove();
        }
        Element heading=doc.selectFirst("h1,h2,h3");
        String title=heading!=null?heading.text():doc.title();
        int n=sections.size();sections.add(title.isEmpty()?"Section "+(n+1):title);
        out.append("<section id=s").append(n).append(">").append(clean.clean(doc).body().html()).append("</section>");
      }
      if(sections.isEmpty())throw new IOException();
      return out.toString().getBytes(StandardCharsets.UTF_8);
    }
  }
  void progress(){if(ready&&!closed)host.status.setText(Math.round(100*position())+"%  ·  Contents");}
  protected void onScrollChanged(int l,int t,int x,int y){super.onScrollChanged(l,t,x,y);progress();}
  int extent(){return Math.max(1,computeVerticalScrollRange()-getHeight());}
  public double position(){return ready?Math.max(0,Math.min(1,getScrollY()/(double)extent())):-1;}
  public void jump(double place){scrollTo(0,(int)Math.round(extent()*place));}
  public void find(String text){clearMatches();host.count.setText("");if(!text.isEmpty())findAllAsync(text);}
  public void next(boolean forward){findNext(forward);}
  public void page(int d){if(d>0)pageDown(false);else pageUp(false);}
  public void zoom(int d){
    double fraction=position();
    fontSize=Math.max(70,Math.min(210,fontSize+10*d));getSettings().setTextZoom(fontSize);
    host.prefs.edit().putInt("bookSize",fontSize).apply();
    postDelayed(()->{if(!closed&&fraction>=0)jump(fraction);},230);
  }
  void option(int which){
    if(!ready)return;
    if(which==6){host.dialog().setTitle("Contents").setItems(sections.toArray(new String[0]),
        (d,i)->loadUrl(root+"text#s"+i)).show();return;}
    String key=new String[]{"face","leading","margin"}[which-3];
    String[] choices=new String[][]{{"Serif","Sans serif","Monospace"},{"Compact","Regular","Relaxed"},{"Narrow","Regular","Wide"}}[which-3];
    host.dialog().setSingleChoiceItems(choices,host.prefs.getInt(key,which==3?0:1),(d,i)->{
      d.dismiss();host.prefs.edit().putInt(key,i).apply();host.refresh();
    }).show();
  }
  public void close(){closed=true;ready=false;stopLoading();((ViewGroup)getParent()).removeView(this);destroy();}
}
