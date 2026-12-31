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
      catch(IOException ex){android.util.Log.w("Phonemacs","Theme storage unavailable");}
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
  private final Icon left,more,cursor,star;
  private final FileObserver watch;
  private final Typeface mono,inter;
  private final Path home;
  private final float density;
  private int fg,bg,muted,key;
  private boolean dark,ime,collapsed,ready,reading;
  private int echoPixels;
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
    star=new Icon("M-x",v->send("mx"));
    file=text("",14);separator=text("  ›  ",15);heading=text("",14);
    file.setMaxWidth(dp(148));
    file.setOnClickListener(v->send("buffers"));
    heading.setOnClickListener(v->send("headings"));
    file.setContentDescription("Switch buffer");heading.setContentDescription("Find a heading");
    mode.addView(cursor,dp(48),F);mode.addView(file,W,F);mode.addView(separator,W,F);
    mode.addView(heading,new LinearLayout.LayoutParams(0,F,1));mode.addView(star,dp(48),F);
    keys.setPadding(dp(6),dp(3),dp(6),dp(4));
    for(int i=0;i<LABEL.length;i++){
      final String cmd=MOD[i];TextView t=text(LABEL[i],13);t.setGravity(Gravity.CENTER);
      t.setTypeface(i==6?inter:mono);t.setContentDescription(cmd);
      LinearLayout.LayoutParams par=new LinearLayout.LayoutParams(0,F,1);
      par.setMargins(dp(2),0,dp(2),0);keys.addView(t,par);
      t.setOnClickListener(v->{
        if(cmd.equals("hide")){collapsed=true;update();return;}
        if(cmd.equals("escape")) escape(false);
        else send(cmd);
      });
      // Press feedback survives an asynchronous state refresh and covers quick taps.
      t.setOnTouchListener((v,e)->{
        switch(e.getActionMasked()){
          case MotionEvent.ACTION_DOWN:
            v.setTag(Boolean.TRUE); v.animate().scaleX(.94f).scaleY(.94f).setDuration(55).start();
            update(); break;
          case MotionEvent.ACTION_UP:
          case MotionEvent.ACTION_CANCEL:
            v.animate().scaleX(1).scaleY(1).setDuration(110).start();
            v.postDelayed(()->{if(!v.isPressed()){v.setTag(null);update();}},145); break;
        }
        return false;
      });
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
        if("git-request".equals(name)) checkpoint();
        if("echo-layout".equals(name)) echo();
        if(name!=null && name.matches("diff-[0-9]+")) diff(name);}
    };
    watch.startWatching();
    root.post(()->{root.requestApplyInsets();read();echo();});
  }
  private void diff(String name) {
    NotesGit.worker.execute(()->{
      Path file=home.resolve(name);
      try {
        byte[] input=Files.readAllBytes(file);
        Files.deleteIfExists(file);
        int offset=0;
        while(offset<input.length && input[offset]!=10) offset++;
        String page=new String(input,0,offset,"UTF-8");
        String edits=NotesGit.changes(home.resolve("notes"),page,
            Arrays.copyOfRange(input,offset+1,input.length));
        send("diff/"+name.substring(5)+edits);
      }catch(Exception|LinkageError e){
        android.util.Log.w("Phonemacs","Gutter unavailable: "+e.getClass().getSimpleName());
      }finally{try{Files.deleteIfExists(file);}catch(IOException ignored){}}
    });
  }
  private void checkpoint(){
    NotesGit.worker.execute(()->{
      try {
        String hash=NotesGit.save(home.resolve("notes").toFile());
        send("git-saved/"+hash);
      }catch(Exception|LinkageError e){
        android.util.Log.w("Phonemacs","Local Git failed: "+e.getClass().getName());
        if ((a.getApplicationInfo().flags & 2)!=0) android.util.Log.w("Phonemacs","Debug Git",e);
        send("git-failed");
      }
    });
  }
  private void echo(){
    IO.execute(()->{
      try{
        String layout=new String(Files.readAllBytes(home.resolve("echo-layout")),"UTF-8");
        int overlap=layout.matches("[0-9]+") ? Integer.parseInt(layout) : 0;
        root.post(()->{
          reading=layout.equals("prompt")||layout.equals("echo");
          echoPixels=Math.min(dp(40),overlap);
          update();
        });
      }catch(IOException ignored){}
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
    mode.setBackgroundColor(bg);
    LinearLayout.LayoutParams bar=(LinearLayout.LayoutParams)mode.getLayoutParams();
    if(bar.topMargin!=-echoPixels){bar.topMargin=-echoPixels;mode.setLayoutParams(bar);}
    mode.setVisibility(ready&&!reading&&state.optInt(4)==0?View.VISIBLE:View.GONE);
    keys.setVisibility(ime&&!collapsed&&ready?View.VISIBLE:View.GONE);
    top.setVisibility(ready?View.VISIBLE:View.GONE);
    file.setText(state.optString(0)+(state.optInt(3)>0?" •":""));
    heading.setText(state.optString(2));separator.setVisibility(heading.length()>0?View.VISIBLE:View.GONE);
    Typeface face=state.optInt(5)==1?inter:mono;
    file.setTypeface(face,Typeface.BOLD);heading.setTypeface(face);
    file.setTextColor(fg);heading.setTextColor(muted);separator.setTextColor(muted);
    cursor.setContentDescription(state.optString(1)+" mode");
    for(Icon i:new Icon[]{left,more,cursor,star}) i.invalidate();
    for(int i=0;i<keys.getChildCount();i++){
      TextView t=(TextView)keys.getChildAt(i);
      boolean armed=state.optString(7).contains(MOD[i]),locked=state.optString(8).contains(MOD[i]);
      boolean tap=Boolean.TRUE.equals(t.getTag());
      t.setTextColor(tap||locked?bg:armed?(dark?0xff18181b:Color.WHITE):fg);
      t.setBackground(rounded(tap||locked?fg:armed?(dark?0xffc9cbff:0xff675a9f):key,8));
      t.setPaintFlags(locked?t.getPaintFlags()|Paint.UNDERLINE_TEXT_FLAG:t.getPaintFlags()&~Paint.UNDERLINE_TEXT_FLAG);
      if(Build.VERSION.SDK_INT>=30)t.setStateDescription(locked?"Locked":armed?"Next key":null);
    }
  }
  private void escape(boolean recover){
    // read-event, partial prefixes, and recursive edits can consume ordinary Lisp events.
    // Deliver the real keyboard interrupt first, then reset the UI once Emacs unwinds.
    long now=SystemClock.uptimeMillis();
    for(int action:new int[]{KeyEvent.ACTION_DOWN,KeyEvent.ACTION_UP})
      a.dispatchKeyEvent(new KeyEvent(now,now,action,KeyEvent.KEYCODE_G,0,
        KeyEvent.META_CTRL_ON|KeyEvent.META_CTRL_LEFT_ON, KeyCharacterMap.VIRTUAL_KEYBOARD,0,
        KeyEvent.FLAG_SOFT_KEYBOARD, InputDevice.SOURCE_KEYBOARD));
    root.postDelayed(()->send(recover?"recover":"escape"),95);
  }
  private Dialog active;
  private void menu(boolean right){
    if(!ready || active!=null)return;
    LinearLayout list=new LinearLayout(a);list.setOrientation(LinearLayout.VERTICAL);
    ScrollView scroll=new ScrollView(a);scroll.addView(list);
    list.setPadding(dp(12),dp(10),dp(12),dp(12));
    Dialog win=new Dialog(a,android.R.style.Theme_Material_Dialog_NoActionBar);
    active=win;
    win.setOnDismissListener(d->active=null);
    win.setCanceledOnTouchOutside(true);
    win.setContentView(scroll);
    Window window=win.getWindow();
    window.setBackgroundDrawable(rounded(bg,22));
    window.setDimAmount(dark?.50f:.24f);
    window.setGravity(Gravity.CENTER);
    window.setSoftInputMode(WindowManager.LayoutParams.SOFT_INPUT_ADJUST_RESIZE);
    window.getDecorView().setClipToOutline(true);
    if(right){
      item(win,list,"Escape","C-g","recover");
      item(win,list,"Find a heading","SPC m g g","headings");item(win,list,"Search buffer","SPC s s","search");
      item(win,list,"Change TODO state","SPC m t","todo");item(win,list,"Capture","SPC n n","capture");
      item(win,list,"Save buffer","SPC f s","save");item(win,list,"Local Git checkpoint","SPC g S","sync");
      item(win,list,state.optInt(5)>0?"JetBrains Mono NL":"Inter",state.optInt(5)>0?"SPC t x":"SPC t n","font");
      item(win,list,state.optInt(4)>0?"Show mode line":"Hide mode line","SPC t m","bar");
      item(win,list,state.optInt(6)>0?"Turn off Auto Fill":"Turn on Auto Fill","SPC t a","fill");
      item(win,list,"All commands","M-x","mx");

    }else{
      item(win,list,"Find a file","SPC .","files");item(win,list,"Open buffers","SPC b b","buffers");
      item(win,list,"Agenda","SPC n a","agenda");
      item(win,list,"Capture","SPC n n","capture");
      section(list,"Bookmarks");
      item(win,list,"Set bookmark","C-x r m","set-bookmark");
      JSONArray saved=state.optJSONArray(10);
      if(saved!=null)for(int i=0;i<saved.length();i++)
        item(win,list,saved.optString(i),"","jump/"+saved.optString(i));
      if(saved!=null&&saved.length()>0)item(win,list,"All bookmarks","C-x r b","bookmark");
      section(list,"Recent files");

      JSONArray files=state.optJSONArray(9);
      if(files!=null) for(int i=0;i<files.length();i++)item(win,list,files.optString(i),"","recent/"+files.optString(i));
      item(win,list,"All recent files","SPC f r","recent");
    }
    win.show();
    int width=Math.min(dp(356),root.getWidth()-dp(40));
    int height=Math.max(dp(140),root.getHeight()-root.getPaddingBottom()-root.getPaddingTop()-dp(48));
    list.measure(View.MeasureSpec.makeMeasureSpec(width,View.MeasureSpec.EXACTLY),
                 View.MeasureSpec.makeMeasureSpec(0,View.MeasureSpec.UNSPECIFIED));
    window.setLayout(width,Math.min(height,list.getMeasuredHeight()));
  }
  private void section(LinearLayout list,String label){
    TextView title=text(label,13);title.setTextColor(muted);
    title.setPadding(dp(13),dp(6),0,0);title.setAccessibilityHeading(true);
    list.addView(title,F,dp(39));
  }
  private void item(Dialog win,LinearLayout list,String title,String shortcut,String action){
    LinearLayout v=row();v.setPadding(dp(13),0,dp(13),0);
    v.addView(text(title,15),new LinearLayout.LayoutParams(0,F,1));
    TextView binding=text(shortcut,12);binding.setTextColor(muted);binding.setTypeface(mono);v.addView(binding,W,F);
    v.setOnClickListener(x->{win.dismiss();if(action.equals("recover"))root.post(()->escape(true));else send(action);});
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
        case "Files": p.setStrokeWidth(1.95f);p.setStyle(Paint.Style.STROKE);c.drawRoundRect(-10,-8,10,8,3,3,p);c.drawLine(-3,-8,-3,8,p);break;
        case "Quick commands": for(int i=-6;i<=6;i+=6)c.drawCircle(i,0,1.85f,p);break;
        case "M-x":
          android.graphics.Path starPath=new android.graphics.Path();
          for(int k=0;k<10;k++){
            double angle=k*Math.PI/5-Math.PI/2;
            float r=k%2==0?12.3f:6.2f;
            float x=r*(float)Math.cos(angle),y=r*(float)Math.sin(angle)+.8f;
            if(k==0)starPath.moveTo(x,y);else starPath.lineTo(x,y);
          }
          starPath.close();p.setPathEffect(new CornerPathEffect(2.6f));
          c.drawPath(starPath,p);p.setPathEffect(null);p.setColor(bg);
          for(int i:new int[]{-1,1})c.drawLine(i*2.0f,-1.3f,i*2.0f,1.3f,p);
          break;
        default:
          switch(state.optString(1)){
            case "insert":
              c.drawRoundRect(-9,-7,5,8,4,4,p);
              c.drawLine(8,-7,8,8,p);
              p.setColor(bg);for(int i:new int[]{-1,1})c.drawLine(i*2.45f-1,-1,i*2.45f-1,1,p);
              break;
            case "visual": p.setColor(muted);c.drawRect(-7,-5,7,5,p);p.setColor(fg);
              for(int i:new int[]{-1,1}){c.drawLine(i*7,-6,i*7,6,p);c.drawCircle(i*7,i*7,2,p);c.drawLine(i*2,-1,i*2,1,p);}break;
            default:c.drawRoundRect(-7,-8,7,8,4,4,p);p.setColor(bg);for(int i:new int[]{-1,1})c.drawLine(i*2.5f,-1,i*2.5f,1,p);
          }
      }
    }
  }
}
