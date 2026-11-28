package hearth.examples.enums;

public enum ExampleJavaEnumWithConstantBodies {
  VALUE1 {
    @Override
    public String describe() {
      return "first";
    }
  },
  VALUE2 {
    @Override
    public String describe() {
      return "second";
    }
  };

  public abstract String describe();
}
