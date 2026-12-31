package dev.ckg.orgphone;

import android.graphics.*;
import android.graphics.pdf.*;
import android.os.*;
import android.util.LruCache;
import android.view.*;
import android.widget.OverScroller;
import java.io.*;
import java.util.ArrayList;
import java.util.Arrays;

/** Continuous pages. The renderer is owned by one worker. The UI owns the
 * bitmap cache and always schedules visible pages before speculative work. */
final class BookPdf extends View implements Books.Document {
  final Books host;
  final OverScroller scroller;
  final GestureDetector touch;
  final ScaleGestureDetector pinch;
  final Paint ink=new Paint(Paint.FILTER_BITMAP_FLAG),tint=new Paint();
  final LruCache<Integer,Bitmap> cache=new LruCache<Integer,Bitmap>(44*1024*1024){
    protected int sizeOf(Integer key,Bitmap image){return image.getAllocationByteCount();}
  };
  volatile boolean closed;
  PdfRenderer pdf;
  float[] ratio;
  int[] top;
  float scale=1;
  int x,y,width,gap;
  double start;
  boolean busy;
  volatile int generation;
  int current=-1;
  final ArrayList<Match> matches=new ArrayList<>();
  static class Match {
    int page;
    ArrayList<RectF> boxes=new ArrayList<>();
    Match(int p){page=p;}
  }
  BookPdf(Books a,File file,double at){
    super(a);host=a;start=at;gap=a.dp(6);
    setBackgroundColor(a.dark?0xff09090b:0xffe3e3e6);
    if(a.dark)ink.setColorFilter(new ColorMatrixColorFilter(new float[]{
      -.86f,0,0,0,242,0,-.86f,0,0,242,0,0,-.86f,0,245,0,0,0,1,0}));
    scroller=new OverScroller(a);
    pinch=new ScaleGestureDetector(a,new ScaleGestureDetector.SimpleOnScaleGestureListener(){
      public boolean onScale(ScaleGestureDetector d){
        resize(scale*d.getScaleFactor(),d.getFocusX(),d.getFocusY());return true;
      }
    });
    touch=new GestureDetector(a,new GestureDetector.SimpleOnGestureListener(){
      public boolean onDown(MotionEvent e){scroller.forceFinished(true);return true;}
      public boolean onScroll(MotionEvent e,MotionEvent m,float dx,float dy){
        if(!pinch.isInProgress())move(x+Math.round(dx),y+Math.round(dy));return true;
      }
      public boolean onDoubleTap(MotionEvent e){resize(scale>1.1f?1:2,e.getX(),e.getY());return true;}
      public boolean onFling(MotionEvent e,MotionEvent m,float vx,float vy){
        if(top!=null&&!pinch.isInProgress()){
          scroller.fling(x,y,(int)-vx,(int)-vy,0,width-getWidth(),0,limit());postInvalidateOnAnimation();}
        return true;
      }
    });
    a.worker.execute(()->{
      try{
        ParcelFileDescriptor fd=ParcelFileDescriptor.open(file,ParcelFileDescriptor.MODE_READ_ONLY);
        try{pdf=new PdfRenderer(fd);}catch(Exception e){fd.close();throw e;}
        int n=pdf.getPageCount();if(n<1||n>50000)throw new IOException();
        float[] r=new float[n];
        for(int i=0;i<n&&!closed;i++)try(PdfRenderer.Page p=pdf.openPage(i)){
          r[i]=Math.max(.05f,Math.min(16,p.getHeight()/(float)p.getWidth()));
        }
        a.ui.post(()->{if(!closed){ratio=r;layoutPages(start);}});
      }catch(Exception e){a.ui.post(()->{if(!closed)a.status.setText("Unreadable PDF");});}
    });
  }
  public boolean onTouchEvent(MotionEvent e){pinch.onTouchEvent(e);touch.onTouchEvent(e);return true;}
  public void computeScroll(){if(scroller.computeScrollOffset()){move(scroller.getCurrX(),scroller.getCurrY());postInvalidateOnAnimation();}}
  int pages(){return ratio==null?0:ratio.length;}
  int limit(){return Math.max(0,top[pages()]-gap-getHeight());}
  int index(int offset){
    int i=Arrays.binarySearch(top,offset);return Math.min(pages()-1,Math.max(0,i>=0?i:-i-2));
  }
  int height(int i){return top[i+1]-top[i]-gap;}
  void move(int left,int dy){
    if(top==null)return;
    x=Math.max(0,Math.min(width-getWidth(),left));y=Math.min(limit(),Math.max(0,dy));
    int i=index(y+getHeight()/2);
    String label=(i+1)+" / "+pages();
    if(!label.contentEquals(host.status.getText()))host.status.setText(label);
    invalidate();
  }
  void layoutPages(double at){
    if(ratio==null||getWidth()==0)return;
    width=Math.round(scale*getWidth());top=new int[pages()+1];
    for(int i=0;i<pages();i++)top[i+1]=top[i]+Math.max(1,Math.round(width*ratio[i]))+gap;
    jump(at);
  }
  protected void onSizeChanged(int w,int h,int oldW,int oldH){
    if(w!=oldW)layoutPages(top==null?start:position());else move(x,y);
  }
  public void jump(double at){
    if(top==null)return;
    scroller.forceFinished(true);
    double page=Math.max(0,Math.min(1,at))*pages();
    int i=Math.min((int)(page+1e-7),pages()-1);
    move(x,top[i]+(int)Math.round((page-i)*height(i)));
  }
  public double position(){if(top==null)return -1;int i=index(y);return (i+Math.min(1,(y-top[i])/(double)height(i)))/pages();}
  public void page(int d){if(top!=null){scroller.startScroll(x,y,0,d*(int)(getHeight()*.9f));invalidate();}}
  public void zoom(int d){resize(d==0?1:scale*(d>0?1.25f:.8f),getWidth()/2f,getHeight()/2f);}
  void resize(float z,float cx,float cy){
    if(top==null)return;
    float old=scale;scale=Math.max(1,Math.min(4,z));if(scale==old)return;
    int origin=index(y+(int)cy);
    float v=(y+cy-top[origin])/height(origin),u=(x+cx)/width;
    layoutPages(position());move((int)(u*width-cx),(int)(top[origin]+v*height(origin)-cy));
  }
  int resolution(int i){return Math.max(1,Math.min(Math.min(3200,width),(int)Math.sqrt(3200000/ratio[i])));}
  boolean needs(int i){
    if(failed.contains(i))return false;Bitmap b=cache.get(i);return b==null||(!pinch.isInProgress()&&b.getWidth()<resolution(i)*.92);
  }
  void schedule(int first,int last){
    if(busy||closed)return;
    for(int i=first;i<=last;i++)if(needs(i)){render(i);return;}
    if(last+1<pages()&&needs(last+1))render(last+1);
    else if(first>0&&needs(first-1))render(first-1);
  }
  void render(int i){
    int w=resolution(i),h=Math.max(1,Math.round(w*ratio[i]));busy=true;
    host.worker.execute(()->{
      if(closed)return;
      Bitmap b;
      try(PdfRenderer.Page p=pdf.openPage(i)){
        b=Bitmap.createBitmap(w,h,Bitmap.Config.ARGB_8888);b.eraseColor(Color.WHITE);
        Matrix fit=new Matrix();fit.setScale(w/(float)p.getWidth(),h/(float)p.getHeight());
        p.render(b,null,fit,PdfRenderer.Page.RENDER_MODE_FOR_DISPLAY);
      }catch(Exception|OutOfMemoryError e){
        host.ui.post(()->{if(!closed){busy=false;failed.add(i);host.toast("Cannot render page "+(i+1));invalidate();}});return;
      }
      final Bitmap ready=b;ready.prepareToDraw();
      host.ui.post(()->{if(!closed){cache.put(i,ready);busy=false;invalidate();}});
    });
  }
  final java.util.Set<Integer> failed=new java.util.HashSet<>();
  protected void onDraw(Canvas c){
    if(top==null||closed)return;
    int first=index(y),last=index(y+getHeight());
    schedule(first,last);
    for(int i=first;i<=last;i++){
      Bitmap b=cache.get(i);int t=top[i]-y;
      if(b!=null)c.drawBitmap(b,null,new Rect(-x,t,width-x,t+height(i)),ink);
      else{tint.setColor(host.paper);c.drawRect(-x,t,width-x,t+height(i),tint);}
    }
    if(current>=0){
      Match m=matches.get(current);tint.setColor(0x99f2b27f);
      for(RectF box:m.boxes)c.drawRect(box.left*width-x,box.top*height(m.page)+top[m.page]-y,
        box.right*width-x,box.bottom*height(m.page)+top[m.page]-y,tint);
    }
  }
  public void find(String term){
    int id=++generation;matches.clear();current=-1;invalidate();host.count.setText("");
    if(term.isEmpty()||top==null)return;
    if(Build.VERSION.SDK_INT<35){host.toast("PDF text search needs Android 15 or newer");return;}
    host.count.setText("…");scan(term,id,0);
  }
  // Yield between pages so a new viewport can render during a long search.
  void scan(String term,int id,int page){
    if(closed||id!=generation)return;
    host.worker.execute(()->{
      if(closed||generation!=id)return;
      ArrayList<Match> found=new ArrayList<>();
      try(PdfRenderer.Page p=pdf.openPage(page)){
        for(android.graphics.pdf.models.PageMatchBounds result:p.searchText(term)){
          Match m=new Match(page);
          for(RectF b:result.getBounds())m.boxes.add(new RectF(b.left/p.getWidth(),b.top/p.getHeight(),b.right/p.getWidth(),b.bottom/p.getHeight()));
          if(!m.boxes.isEmpty())found.add(m);
        }
      }catch(Exception e){host.ui.post(()->{if(!closed&&id==generation)host.count.setText("Error");});return;}
      host.ui.post(()->{
        if(closed||id!=generation)return;
        matches.addAll(found);
        if(current<0&&!matches.isEmpty())next(true);
        boolean more=page+1<pages();
        host.count.setText((current+1)+"/"+matches.size()+(more?"…":""));
        if(more)scan(term,id,page+1);
      });
    });
  }
  public void next(boolean forward){
    int n=matches.size();if(n==0)return;
    current=(current+(forward?1:-1)+n)%n;Match m=matches.get(current);RectF box=m.boxes.get(0);
    scroller.forceFinished(true);
    move((int)(box.centerX()*width-getWidth()/2f),(int)(top[m.page]+box.top*height(m.page)-getHeight()/3f));
    host.count.setText((current+1)+"/"+n);
  }
  public void close(){closed=true;cache.evictAll();host.worker.execute(()->{if(pdf!=null)pdf.close();});}
}
