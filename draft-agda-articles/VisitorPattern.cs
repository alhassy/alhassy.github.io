using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using System.Threading.Tasks;

// DocumentPart ::= PlainText string | BoldText string | Hyperlink string string
namespace First {

  public abstract class DocumentPart {
    public string Text { get; private set; }
  }

  public class PlainText : DocumentPart { }
  public class BoldText : DocumentPart { }
  public class Hyperlink : DocumentPart {
    public string Url { get; private set; }
  }

} // First

/* ToHTML : DocumentPart -> String
 * ToHTML(PlainText s) = s
 * ToHTML(BoldText s) = "<b>" + s + "</b>"
 * ToHTML(Hyperlink s u) = "<a href=\"" + u + "\">" + s + "</a>"
 */
namespace Second {

  public abstract class DocumentPart {
    public string Text { get; private set; }
    public abstract string ToHTML();
  }

  public class PlainText : DocumentPart {
    public override string ToHTML() { return Text; }
  }
  public class BoldText : DocumentPart {
    public override string ToHTML() { return "<b>" + Text + "</b>"; }
  }
  public class Hyperlink : DocumentPart {
    public string Url { get; private set; }
    public override string ToHTML() { return "<a href=\"" + Url + "\">" + Text + "</a>"; }
  }

} // second
// Disadvantage: each document part needs to know about ToHTML.
// What if I want to make, say, ToLatex() then I'd have to rewrite the
// structure of the interface and then the children.
// But I cannot do such a thing in the case that the datatype is provided by library.
// The best I could do would be to inherit from it just so I can provide support for
// a new method! Moreover, I'd have to inherit each time, or alter my intial inheritance,
// each time I want to define a method over all children of the data type!
// This is unacceptable!
// If only there was a way to "pattern match" over the children.

/*
 *
 */
namespace Three {

  // Interface with overrided method for each child type.
  public interface IVisitor {

    void Visit(PlainText doc);
    void Visit(BoldText doc);
    void Visit(Hyperlink doc);

  }

  // ADT now has an Accept method that takes the visitor and applies its visit call.
  public abstract class DocumentPart {
    public string Text { get; private set; }
    public abstract void Accept(IVisitor visitor);
  }

  // each child applies the visit call to them self
  public class PlainText : DocumentPart { public override void Accept(IVisitor visitor) { visitor.Visit(this); } }
  public class BoldText : DocumentPart { public override void Accept(IVisitor visitor) { visitor.Visit(this); } }
  public class Hyperlink : DocumentPart {
    public string Url { get; private set; }
    public override void Accept(IVisitor visitor) { visitor.Visit(this); }
  }
  // Note that all instance of Accept are identical, but they cannot be moved into the base class (DocumentPart)
  // since Accept is not defined for it, but only for those concrete children.

  public class HTMLVisitor : IVisitor {
    public string Output = "";
    public void Visit(PlainText doc) { Output = doc.Text; }
    public void Visit(BoldText doc) { Output = "<b>" + doc.Text + "</b>"; }
    public void Visit(Hyperlink doc) { Output = "<a href=\"" + doc.Url + "\">" + doc.Text + "</a>"; }
  } // notice how the implementation of the actual document classes remain unchanged!

  /* Usage:
   * var doc = ...;
   * HTMLVisitor visitor = new HTMLVisitor();
   * doc.Accept(visitor);
   * 
   */

  // NOTE: if we add a new visitable, ie a new child type, to the base type, then the IVisitor interface would
  // also need to change by overloading the Visit method to consider it. This would enforce all already implemented visitors to be
  // updated so as to consider it. Hence, \emph{the visitor pattern works best on data structures that don't change.}

} // three

/*
 * This pattern seperates operations from the data structures they work on and so permit adding operations to data
 * structures that you cannot change.
 * 
 * It consissts of an IVisitor with a Visit() for each visitble class,
 * and an IVisitible provding Accept(IVisitor).
 */

// Note that ToHTML is nothing but a fold, a catamorphism, and so the visitor pattern is simply OOP's version of folds :p

namespace MyMaybe {

  // Maybe T ::= Nothing | Just T
  public abstract class Maybe<T> {
    public interface IVisitor {
      T Visit(Nothing<T> maybe);
      T Visit(Just<T> maybe);
    }

    public abstract T Accept(IVisitor visitor);

  }
  public class Nothing<T> : Maybe<T> {

    public override T Accept(IVisitor visitor) { return visitor.Visit(this); }
  }
  public class Just<T> : Maybe<T> {
    public override T Accept(IVisitor visitor) { return visitor.Visit(this); }

    public readonly T Value;
    public Just(T value) { this.Value = value; }
  }

  // ToNat :: Maybe int -> int
  // ToNat Nothing = -1
  // ToNat (Just n) = n
  public class ToNat : Maybe<int>.IVisitor {
    public int Visit(Nothing<int> maybe) { return -1; }
    public int Visit(Just<int> maybe) { return maybe.Value; }
  }

}

namespace MyMaybe2 {

  public abstract class Maybe<T> {
    public delegate T Visitor(Maybe<T> maybe);
    public abstract T Accept(Visitor visitor);
  }
  public class Nothing<T> : Maybe<T> {
    public override T Accept(Visitor visitor) { return visitor(this); }
  }
  public class Just<T> : Maybe<T> {
    public override T Accept(Visitor visitor) { return visitor(this); }

    public readonly T Value;
    public Just(T value) { this.Value = value; }
  }

  public static class Silly {
    public static Maybe<int>.Visitor v = maybe => 5;


  }
}