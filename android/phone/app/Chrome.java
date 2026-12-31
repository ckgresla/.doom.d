package dev.ckg.orgphone;

import android.app.*;
import android.content.*;
import android.content.res.Configuration;
import android.graphics.*;
import android.graphics.drawable.*;
import android.os.*;
import android.text.TextUtils;
import android.view.*;
import android.widget.*;
import org.json.JSONArray;
import java.io.*;
import java.nio.file.*;
import java.nio.file.Path;
import java.util.*;
import java.util.concurrent.*;

final class Chrome {
  static final String EDITOR = "org.gnu.emacs.EmacsActivity";
  static final ExecutorService IO=Executors.newSingleThreadExecutor();
  static final class Lifecycle implements Application.ActivityLifecycleCallbacks {
    private final Map<Activity,Chrome> views=new HashMap<>();
    Lifecycle(Application app) {
      appearance(app, night(app));
      app.registerComponentCallbacks(new ComponentCallbacks(){
        public void onLowMemory(){}
        public void onConfigurationChanged(Configuration c){
          boolean dark = (c.uiMode & Configuration.UI_MODE_NIGHT_MASK) == Configuration.UI_MODE_NIGHT_YES;
          appearance(app, dark);
          for(Chrome v:views.values()) {v.theme(dark);v.send(dark?"dark":"light");}
        }
      });
    }
    void appearance(Context app, boolean dark){
      try { Files.write(new File(app.getFilesDir(),"appearance").toPath(),
            (dark?"dark":"light").getBytes("UTF-8")); }
      catch(IOException ex){android.util.Log.w("OrgPhone","Theme storage unavailable");}
    }
    public void onActivityCreated(Activity a,Bundle b){
      if(a.getClass().getName().equals(EDITOR)) views.put(a,new Chrome(a));
    }
    public void onActivityDestroyed(Activity a){Chrome v=views.remove(a); if(v!=null)v.watch.stopWatching();}
    public void onActivityPaused(Activity a){}
    public void onActivityResumed(Activity a){}
    public void onActivitySaveInstanceState(Activity a,Bundle b){}
    public void onActivityStopped(Activity a){}
    public void onActivityStarted(Activity a){}
  }
  static boolean night(Context c){
    return (c.getResources().getConfiguration().uiMode & Configuration.UI_MODE_NIGHT_MASK)==Configuration.UI_MODE_NIGHT_YES;
  }
  private final Activity a;
  private final LinearLayout root,top,mode,keys;
  private final TextView file,heading,separator;
  private final Icon left,more,cursor,wand;
  private final FileObserver watch;
  private final Typeface mono,inter;
  private final Path home;
  private final float density;
  private int fg,bg,muted,key;
  private boolean dark,ime,collapsed,ready;
  private JSONArray state=new JSONArray();
  private static final String[] MOD={"escape","tab","control","shift","meta","alt","hide"};
  private static final String[] LABEL={"Esc","Tab","Ctrl","Shift","Meta","Alt","⌄"};
  private int dp(float v){return Math.round(v*density);}
  private LinearLayout row(){LinearLayout l=new LinearLayout(a);l.setGravity(Gravity.CENTER_VERTICAL);return l;}
  private TextView text(String label,int size){
    TextView t=new TextView(a);
    t.setSingleLine();t.setText(label);t.setTextSize(size);t.setGravity(Gravity.CENTER_VERTICAL);
    t.setIncludeFontPadding(false);t.setEllipsize(TextUtils.TruncateAt.END);
    t.setTypeface(inter);t.setTextColor(fg);
    return t;
  }
  private static final int F=-1, W=-2;
  Chrome(Activity activity) {
    a=activity; density=a.getResources().getDisplayMetrics().density;home=a.getFilesDir().toPath();
    mono=Typeface.createFromFile(home.resolve("fonts/JetBrainsMonoNL-Regular.ttf").toFile());
    inter=Typeface.createFromFile(home.resolve("fonts/Inter-Regular.ttf").toFile());
    root=row();root.setOrientation(LinearLayout.VERTICAL);
    top=row();mode=row();keys=row();
    ViewGroup content=a.findViewById(android.R.id.content);
    View editor=content.getChildAt(0);
    content.removeView(editor);
    editor.setFitsSystemWindows(false);
    content.addView(root,new FrameLayout.LayoutParams(F,F));
    root.addView(top,F,dp(46));
    root.addView(editor,new LinearLayout.LayoutParams(F,0,1));
    root.addView(mode,F,dp(42));
    root.addView(keys,F,dp(48));
    top.setPadding(dp(6),0,dp(6),0);
    left=new Icon("Files",v->menu(false));
    more=new Icon("Quick commands",v->menu(true));
    top.addView(left,dp(48),F);
    top.addView(new View(a),new LinearLayout.LayoutParams(0,1,1));
    top.addView(more,dp(48),F);
    mode.setPadding(dp(6),0,dp(6),0);
    cursor=new Icon("Normal",v->send("mode"));
    wand=new Icon("M-x",v->send("mx"));
    file=text("",14);separator=text("  ›  ",15);heading=text("",14);
    file.setMaxWidth(dp(148));
    file.setOnClickListener(v->send("buffers"));
    heading.setOnClickListener(v->send("headings"));
    file.setContentDescription("Switch buffer");heading.setContentDescription("Find a heading");
    mode.addView(cursor,dp(48),F);mode.addView(file,W,F);mode.addView(separator,W,F);
    mode.addView(heading,new LinearLayout.LayoutParams(0,F,1));mode.addView(wand,dp(48),F);
    keys.setPadding(dp(6),dp(3),dp(6),dp(4));
    for(int i=0;i<LABEL.length;i++){
      final String cmd=MOD[i];TextView t=text(LABEL[i],13);t.setGravity(Gravity.CENTER);
      t.setTypeface(i==6?inter:mono);t.setContentDescription(cmd);
      LinearLayout.LayoutParams par=new LinearLayout.LayoutParams(0,F,1);
      par.setMargins(dp(2),0,dp(2),0);keys.addView(t,par);
      t.setOnClickListener(v->{if(cmd.equals("hide")){collapsed=true;update();}else send(cmd);});
    }
    root.setOnApplyWindowInsetsListener((v,in)->{
      int bottom=in.getSystemWindowInsetBottom();
      boolean open=bottom>dp(110);
      if(!open)collapsed=false;
      ime=open;
      v.setPadding(in.getSystemWindowInsetLeft(),in.getSystemWindowInsetTop(),in.getSystemWindowInsetRight(),bottom);
      keys.setVisibility(ime&&!collapsed&&ready?View.VISIBLE:View.GONE);
      return in.consumeSystemWindowInsets();
    });
    theme(night(a));
    watch=new FileObserver(home.toFile(),FileObserver.MOVED_TO){
      public void onEvent(int event,String name){if("editor-state".equals(name)) read();
        if("git-request".equals(name)) checkpoint();}
    };
    watch.startWatching();
    root.post(()->{root.requestApplyInsets();read();});
  }
  private void checkpoint(){
    NotesGit.worker.execute(()->{
      try {
        String hash=NotesGit.save(home.resolve("notes").toFile());
        send("git-saved/"+hash);
      }catch(Exception|LinkageError e){
        android.util.Log.w("OrgPhone","Local Git failed: "+e.getClass().getName());
        if ((a.getApplicationInfo().flags & 2)!=0) android.util.Log.w("OrgPhone","Debug Git",e);
        send("git-failed");
      }
    });
  }
  private void read(){
    IO.execute(()->{
      try{
        JSONArray next=new JSONArray(new String(Files.readAllBytes(home.resolve("editor-state")),"UTF-8"));
        root.post(()->{state=next;ready=true;update();});
      }catch(Exception e){ /* No state until the first buffer is ready. */ }
    });
  }
  private void send(String cmd){
    if(!ready)return;
    IO.execute(()->{
      try {
        Path dir=Files.createDirectories(home.resolve("incoming"));
        Path temp=Files.createTempFile(home,"tap",null);
        Files.write(temp,cmd.getBytes("UTF-8"));
        Files.move(temp,dir.resolve(String.format(Locale.ROOT,"%019d",System.nanoTime())),StandardCopyOption.ATOMIC_MOVE);
      } catch(IOException ex){root.post(()->Toast.makeText(a,"Editor action unavailable",Toast.LENGTH_SHORT).show());}
    });
  }
  void theme(boolean nightMode){
    dark=nightMode;bg=dark?0xff18181b:Color.WHITE;fg=dark?Color.WHITE:Color.BLACK;
    muted=dark?0xffb7bdc5:0xff68717c;key=dark?0xff28282e:0xfff2f2f5;
    root.setBackgroundColor(bg);
    Window w=a.getWindow();w.setStatusBarColor(bg);w.setNavigationBarColor(bg);
    w.getDecorView().setSystemUiVisibility(dark?0:View.SYSTEM_UI_FLAG_LIGHT_STATUS_BAR|View.SYSTEM_UI_FLAG_LIGHT_NAVIGATION_BAR);
    update();
  }
  private GradientDrawable rounded(int color,int radius){
    GradientDrawable d=new GradientDrawable();d.setColor(color);d.setCornerRadius(dp(radius));return d;
  }
  private void update(){
    mode.setVisibility(ready&&state.optInt(4)==0?View.VISIBLE:View.GONE);
    keys.setVisibility(ime&&!collapsed&&ready?View.VISIBLE:View.GONE);
    top.setVisibility(ready?View.VISIBLE:View.GONE);
    file.setText(state.optString(0)+(state.optInt(3)>0?" •":""));
    heading.setText(state.optString(2));separator.setVisibility(heading.length()>0?View.VISIBLE:View.GONE);
    Typeface face=state.optInt(5)==1?inter:mono;
    file.setTypeface(face,Typeface.BOLD);heading.setTypeface(face);
    file.setTextColor(fg);heading.setTextColor(muted);separator.setTextColor(muted);
    cursor.setContentDescription(state.optString(1)+" mode");
    for(Icon i:new Icon[]{left,more,cursor,wand}) i.invalidate();
    for(int i=0;i<keys.getChildCount();i++){
      TextView t=(TextView)keys.getChildAt(i);
      boolean armed=state.optString(7).contains(MOD[i]),locked=state.optString(8).contains(MOD[i]);
      t.setTextColor(armed||locked?bg:fg);
      t.setBackground(rounded(locked?fg:armed?(dark?0xffc9cbff:0xff675a9f):key,7));
    }
  }
  private void menu(boolean right){
    if(!ready)return;
    LinearLayout list=new LinearLayout(a);list.setOrientation(LinearLayout.VERTICAL);
    ScrollView scroll=new ScrollView(a);scroll.addView(list);
    list.setPadding(dp(12),dp(10),dp(12),dp(12));
    PopupWindow win=new PopupWindow(scroll,Math.min(dp(355),root.getWidth()-dp(24)),W,true);
    win.setBackgroundDrawable(rounded(bg,20));win.setElevation(dp(12));win.setOutsideTouchable(true);
    if(right){
      item(win,list,"Find a heading","SPC m g g","headings");item(win,list,"Search buffer","SPC s s","search");
      item(win,list,"Change TODO state","SPC m t","todo");item(win,list,"Capture","SPC n n","capture");
      item(win,list,"Save buffer","SPC f s","save");item(win,list,"Local Git checkpoint","SPC g S","sync");
      item(win,list,state.optInt(5)>0?"JetBrains Mono NL":"Inter",state.optInt(5)>0?"SPC t x":"SPC t n","font");
      item(win,list,state.optInt(4)>0?"Show mode line":"Hide mode line","SPC t m","bar");
      item(win,list,state.optInt(6)>0?"Turn off Auto Fill":"Turn on Auto Fill","SPC t a","fill");
      item(win,list,"All commands","M-x","mx");
      win.showAsDropDown(more,0,0,Gravity.END);
    }else{
      item(win,list,"Find a file","SPC .","files");item(win,list,"Open buffers","SPC b b","buffers");
      item(win,list,"Bookmarks","","bookmark");item(win,list,"Agenda","SPC n a","agenda");
      item(win,list,"Recent files","SPC f r","recent");
      JSONArray files=state.optJSONArray(9);
      if(files!=null) for(int i=0;i<files.length();i++)item(win,list,files.optString(i),"","recent/"+files.optString(i));
      item(win,list,"Capture","SPC n n","capture");
      win.setHeight(F);win.showAtLocation(root,Gravity.START|Gravity.TOP,0,0);
    }
  }
  private void item(PopupWindow win,LinearLayout list,String title,String shortcut,String action){
    LinearLayout v=row();v.setPadding(dp(13),0,dp(13),0);
    v.addView(text(title,15),new LinearLayout.LayoutParams(0,F,1));
    TextView binding=text(shortcut,12);binding.setTextColor(muted);binding.setTypeface(mono);v.addView(binding,W,F);
    v.setOnClickListener(x->{win.dismiss();send(action);});
    list.addView(v,F,dp(49));
  }
  private final class Icon extends View {
    private final String type;
    Icon(String name,OnClickListener click){super(a);type=name;setContentDescription(name);setOnClickListener(click);}
    @Override protected void drawableStateChanged(){super.drawableStateChanged();invalidate();}
    protected void onDraw(Canvas c){
      c.translate(getWidth()/2f,getHeight()/2f);c.scale(density,density);
      Paint p=new Paint(Paint.ANTI_ALIAS_FLAG);p.setColor(fg);p.setStrokeWidth(1.7f);p.setStrokeCap(Paint.Cap.ROUND);
      if(isPressed()){p.setColor(key);c.drawCircle(0,0,18,p);p.setColor(fg);}
      switch(type){
        case "Files": p.setStyle(Paint.Style.STROKE);c.drawRoundRect(-10,-8,10,8,3,3,p);c.drawLine(-3,-8,-3,8,p);break;
        case "Quick commands": for(int i=-6;i<=6;i+=6)c.drawCircle(i,0,1.6f,p);break;
        case "M-x":
          c.save();c.rotate(-46);c.drawRoundRect(-11,-2.3f,11,2.3f,3,3,p);p.setColor(bg);c.drawRoundRect(4,-1,9.5f,1,1,1,p);c.restore();
          if(isPressed()){p.setColor(fg);for(int[] xy:new int[][]{{-5,-7},{5,-11},{9,4}}){
            int x=xy[0],y=xy[1];c.drawLine(x-2,y,x+2,y,p);c.drawLine(x,y-2,x,y+2,p);}}break;
        default:
          switch(state.optString(1)){
            case "insert": c.drawLine(0,-8,0,8,p);for(int y:new int[]{-8,8})c.drawLine(-4,y,4,y,p);break;
            case "visual": p.setColor(muted);c.drawRect(-7,-5,7,5,p);p.setColor(fg);
              for(int i:new int[]{-1,1}){c.drawLine(i*7,-6,i*7,6,p);c.drawCircle(i*7,i*7,2,p);c.drawLine(i*2,-1,i*2,1,p);}break;
            default:c.drawRoundRect(-7,-8,7,8,4,4,p);p.setColor(bg);for(int i:new int[]{-1,1})c.drawLine(i*2.5f,-1,i*2.5f,1,p);
          }
      }
    }
  }
}
