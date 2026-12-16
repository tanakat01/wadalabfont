//
//
//
public final class Symbol extends LispObject{
  static final Symbol nil=new Symbol("nil");
  static final Symbol quote=new Symbol("quote");
  String name;
  Symbol(String name){ this.name=name;}
  public int getType(){ return SYMBOL; }
  public String getName(){ return name;}
  public String toString(){ return name; }
}
