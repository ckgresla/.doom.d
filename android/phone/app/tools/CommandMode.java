import java.io.File;
import java.util.Arrays;
import org.jf.dexlib2.*;
import org.jf.dexlib2.builder.MutableMethodImplementation;
import org.jf.dexlib2.builder.instruction.*;
import org.jf.dexlib2.iface.*;
import org.jf.dexlib2.immutable.ImmutableMethod;
import org.jf.dexlib2.immutable.reference.ImmutableMethodReference;
import org.jf.dexlib2.rewriter.*;

/** Build-time edit to the pinned GNU Emacs 31.1 EmacsView (R8 name p0).
 * Replace its IC_MODE_NULL return with our factory. Leave native editing,
 * composing and password connections untouched. No host tools ship in the app.
 */
public final class CommandMode {
  static boolean found;
  static Method edit(Method m){
    if(!m.getDefiningClass().equals("Lp0;")||!m.getName().equals("onCreateInputConnection"))return m;
    MutableMethodImplementation body=new MutableMethodImplementation(m.getImplementation());
    var code=body.getInstructions();
    if(body.getRegisterCount()!=8||code.get(10).getOpcode()!=Opcode.CONST_4||
       code.get(11).getOpcode()!=Opcode.RETURN_OBJECT||
       ((BuilderInstruction11n)code.get(10)).getRegisterA()!=6||
       ((BuilderInstruction11n)code.get(10)).getNarrowLiteral()!=0)
      throw new IllegalStateException("Unexpected EmacsView raw connection branch");
    var factory=new ImmutableMethodReference("Ldev/ckg/orgphone/CommandInput;","create",
      Arrays.asList("Landroid/view/View;","Landroid/view/inputmethod/EditorInfo;"),
      "Landroid/view/inputmethod/InputConnection;");
    body.replaceInstruction(10,new BuilderInstruction35c(Opcode.INVOKE_STATIC,2,6,7,0,0,0,factory));
    body.addInstruction(11,new BuilderInstruction11x(Opcode.MOVE_RESULT_OBJECT,6));
    found=true;
    return new ImmutableMethod(m.getDefiningClass(),m.getName(),m.getParameters(),m.getReturnType(),
      m.getAccessFlags(),m.getAnnotations(),m.getHiddenApiRestrictions(),body);
  }
  public static void main(String[] args)throws Exception{
    DexFile source=DexFileFactory.loadDexFile(new File(args[0]),Opcodes.forApi(29));
    DexRewriter editor=new DexRewriter(new RewriterModule(){
      public Rewriter<Method> getMethodRewriter(Rewriters r){return CommandMode::edit;}
    });
    DexFileFactory.writeDexFile(args[1],editor.getDexFileRewriter().rewrite(source));
    if(!found)throw new IllegalStateException("Missing EmacsView");
  }
}
