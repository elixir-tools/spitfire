defmodule Spitfire.EnvTest.Functions do
  @moduledoc false
  def foo, do: :ok
  def bar, do: :ok
  def baz, do: :ok
end

defmodule Spitfire.EnvTest.Macros do
  @moduledoc false
  defmacro with_functions(name, block) do
    quote do
      def unquote(name)() do
        import Spitfire.EnvTest.Functions

        unquote(block)
      end
    end
  end
end

defmodule Spitfire.EnvTest.Raising do
  @moduledoc false
  defmacro raising(_block), do: raise("not supported")
end

defmodule Spitfire.EnvTest.Imported do
  @moduledoc false
  def imported_function, do: :ok
  defmacro imported_macro, do: :ok
end

defmodule Spitfire.EnvTest.Using do
  @moduledoc false

  defmacro __using__(_opts) do
    quote do
      import Spitfire.EnvTest.Imported
    end
  end
end

defmodule Spitfire.EnvTest do
  use ExUnit.Case, async: true

  alias Spitfire.Env

  test "returns aliases at the given position" do
    {:ok, code} =
      Spitfire.container_cursor_to_quoted("""
      defmodule Foo do
        alias Foo.Bar
        alias Foo.Bar.Baz

        alias Alice, as: Bob

        import Bitwise
        import Spitfire.EnvTest.Macros

        @yolo "hi"

        with_functions :run do
          foo = 1
          
          bar = 2
      """)

    assert {
             _ast,
             _state,
             _env,
             cursor_env
           } = Env.expand(code, "foo.ex")

    # variables in scope
    assert cursor_env.variables == [:foo, :bar]

    # current aliases
    assert cursor_env.aliases == [{Bar, Foo.Bar}, {Baz, Foo.Bar.Baz}, {Bob, Alice}]
    # imported macros
    assert {:defp, 2} in (cursor_env.macros |> List.keyfind(Kernel, 0) |> elem(1))

    # imported functions
    assert {:&&&, 2} in (cursor_env.functions |> List.keyfind(Bitwise, 0) |> elem(1))

    # imported functions that were imported inside a macro
    env_test_functions = cursor_env.functions |> List.keyfind(Spitfire.EnvTest.Functions, 0) |> elem(1)
    assert {:foo, 0} in env_test_functions
    assert {:bar, 0} in env_test_functions
    assert {:baz, 0} in env_test_functions

    # module attributes
    assert "yolo" in cursor_env.attrs
  end

  test "a function body does not see the variables of its module" do
    assert variables("""
           defmodule Foo do
             top = 1

             def run(arg) do
               inner = arg
           """) == [:arg, :inner]
  end

  test "a function body with unquote sees the variables of its module" do
    assert variables("""
           defmodule Foo do
             top = 1

             def unquote(top)(arg) do
           """) == [:arg, :top]
  end

  test "the right side of a match does not see the variables of its left side" do
    assert variables("""
           def run(arg) do
             {:ok, result} = fetch(
           """) == [:arg]
  end

  test "a with clause does not see the variables that it binds" do
    assert variables("""
           def run(arg) do
             with {:ok, first} <- fetch(arg),
                  {:ok, second} <- fetch(
           """) == [:arg, :first]
  end

  test "a comprehension binds only the left side of its generators" do
    assert variables("""
           def run(arg) do
             for item <- arg, doubled = item * 2 do
           """) == [:arg, :doubled, :item]
  end

  test "the block of a macro that raises sees the variables around it" do
    assert variables("""
           import Spitfire.EnvTest.Raising

           def run(arg) do
             raising do
               inner = arg
           """) == [:arg, :inner]
  end

  test "the variables of a try block stay in that block" do
    assert variables("""
           def run(arg) do
             try do
               attempt = arg
             rescue
               error ->
           """) == [:arg, :error]

    assert variables("""
           def run(arg) do
             try do
               attempt = arg
             after
               cleanup = 1
             end

           """) == [:arg]
  end

  test "a block that a macro escapes sees the variables of its function" do
    assert variables("""
           defmodule FooTest do
             use ExUnit.Case

             setup %{conn: conn} do
               user = conn
           """) == [:conn, :user]
  end

  test "quoted code sees only its own variables" do
    assert variables("""
           defmodule Foo do
             defmacro __using__(opts) do
               quote do
                 def run(arg) do
           """) == [:arg]

    assert variables("""
           defmodule Foo do
             defmacro __using__(opts) do
               quote do
                 inner = unquote(
           """) == [:opts]
  end

  test "an underscore is not a variable" do
    assert variables("""
           def run(_, arg) do
           """) == [:arg]
  end

  test "has the function around the cursor" do
    assert %{function: {:run, 1}} =
             cursor_env("""
             defmodule Foo do
               def run(arg) do
             """)

    assert %{function: {:__unknown__, 1}} =
             cursor_env("""
             defmodule FooTest do
               use ExUnit.Case

               test "foo" do
             """)

    assert %{function: nil} =
             cursor_env("""
             defmodule Foo do
               def run(arg) do
                 arg
               end

             """)
  end

  test "has no function in the body of a module defined in a function" do
    assert %{function: nil, variables: [:user]} =
             cursor_env("""
             defmodule Foo do
               def run(user) do
                 defmodule Bar do
             """)

    assert %{function: nil} =
             cursor_env("""
             defmodule Foo do
               def run(name) do
                 defmodule name do
             """)
  end

  test "has each arity of the functions before the cursor" do
    assert %{functions: functions} =
             cursor_env("""
             defmodule Foo do
               def run(arg), do: arg
               def run(arg, other, opts \\\\ []), do: {arg, other, opts}

             """)

    assert Enum.sort(functions[Foo]) == [run: 1, run: 2, run: 3]
  end

  test "has the behaviours of the module before the cursor" do
    assert %{behaviours: [:gen_statem, GenServer]} =
             cursor_env("""
             defmodule Foo do
               use GenServer
               @behaviour :gen_statem

             """)

    assert %{behaviours: [Foo.Handler]} =
             cursor_env("""
             defmodule Foo do
               alias Foo.Handler
               @behaviour Handler

               defmodule Bar do
                 @behaviour :gen_statem
               end

             """)

    assert %{behaviours: []} =
             cursor_env("""
             defmodule Foo do
               use GenServer

               defmodule Bar do
             """)
  end

  test "expand/2 has an environment for code without a cursor" do
    code = Code.string_to_quoted!("defmodule Foo do\nend")

    assert {_ast, _state, _env, %{module: nil, behaviours: []}} = Env.expand(code, "foo.ex")
  end

  test "expand/2 preserves the environment at an untagged cursor" do
    code =
      quote do
        import Spitfire.EnvTest.Imported

        __cursor__()
      end

    assert {ast, state, final_env, cursor_env} = Env.expand(code, "foo.ex")

    assert {^ast, ^state, ^final_env, %{default: ^cursor_env}} =
             Env.expand_with_cursor_envs(code, "foo.ex")

    assert imported?(cursor_env.functions, Spitfire.EnvTest.Imported, {:imported_function, 0})
    assert imported?(cursor_env.macros, Spitfire.EnvTest.Imported, {:imported_macro, 0})
  end

  test "expand/2 returns the last cursor environment" do
    code =
      tagged_code("""
      __cursor__(:first)
      import Spitfire.EnvTest.Imported
      __cursor__(:last)
      """)

    assert {_, _, _, cursor_env} = Env.expand(code, "foo.ex")
    assert imported?(cursor_env.functions, Spitfire.EnvTest.Imported, {:imported_function, 0})
  end

  test "returns independent environments for multiple tagged cursors" do
    code =
      tagged_code("""
      __cursor__(:before_import)
      import Spitfire.EnvTest.Imported
      __cursor__(:after_import)
      """)

    assert {_, _, _, %{before_import: before_import, after_import: after_import}} =
             Env.expand_with_cursor_envs(code, "foo.ex")

    refute imported?(before_import.functions, Spitfire.EnvTest.Imported, {:imported_function, 0})
    assert imported?(after_import.functions, Spitfire.EnvTest.Imported, {:imported_function, 0})
  end

  test "captures functions and macros imported through use" do
    code =
      tagged_code("""
      __cursor__(:before_use)
      use Spitfire.EnvTest.Using
      __cursor__(:after_use)
      """)

    assert {_, _, _, %{before_use: before_use, after_use: after_use}} =
             Env.expand_with_cursor_envs(code, "foo.ex")

    refute imported?(before_use.functions, Spitfire.EnvTest.Imported, {:imported_function, 0})
    refute imported?(before_use.macros, Spitfire.EnvTest.Imported, {:imported_macro, 0})
    assert imported?(after_use.functions, Spitfire.EnvTest.Imported, {:imported_function, 0})
    assert imported?(after_use.macros, Spitfire.EnvTest.Imported, {:imported_macro, 0})
  end

  test "keeps nested and sibling module imports lexically isolated" do
    code =
      tagged_code("""
      defmodule Parent do
        __cursor__(:parent)

        defmodule ImportedChild do
          import Spitfire.EnvTest.Imported
          __cursor__(:imported_child)
        end

        defmodule Sibling do
          __cursor__(:sibling)
        end
      end
      """)

    assert {_, _, _, cursor_envs} = Env.expand_with_cursor_envs(code, "foo.ex")

    refute imported?(cursor_envs.parent.functions, Spitfire.EnvTest.Imported, {:imported_function, 0})
    assert imported?(cursor_envs.imported_child.functions, Spitfire.EnvTest.Imported, {:imported_function, 0})
    refute imported?(cursor_envs.sibling.functions, Spitfire.EnvTest.Imported, {:imported_function, 0})
  end

  test "duplicate IDs use the later cursor" do
    code =
      tagged_code("""
      __cursor__(:same)
      import Spitfire.EnvTest.Imported
      __cursor__(:same)
      """)

    assert {_, _, _, %{same: cursor_env}} = Env.expand_with_cursor_envs(code, "foo.ex")
    assert imported?(cursor_env.functions, Spitfire.EnvTest.Imported, {:imported_function, 0})
  end

  test "uses :default for untagged cursors and handles attribute-wrapped cursors" do
    code = {:__block__, [], [{:@, [], [cursor(:tagged)]}, {:__cursor__, [], []}]}

    assert {_, _, _, %{tagged: _, default: _}} = Env.expand_with_cursor_envs(code, "foo.ex")
  end

  test "returns no cursor environments and does not leak cursor state between expansions" do
    tagged = cursor(:first_expansion)

    assert {_, state, _, %{first_expansion: _}} = Env.expand_with_cursor_envs(tagged, "first.ex")
    assert state |> Map.keys() |> Enum.sort() == [:attrs, :functions, :macros]

    assert {_, next_state, _, %{}} = Env.expand_with_cursor_envs(quote(do: :ok), "second.ex")
    assert next_state |> Map.keys() |> Enum.sort() == [:attrs, :functions, :macros]
  end

  defp imported?(imports, module, function) do
    case List.keyfind(imports, module, 0) do
      {^module, functions} -> function in functions
      nil -> false
    end
  end

  defp cursor(id), do: {:__cursor__, [cursor_id: id], []}

  defp variables(code), do: Enum.sort(cursor_env(code).variables)

  defp cursor_env(code) do
    {:ok, code} = Spitfire.container_cursor_to_quoted(code)
    {_ast, _state, _env, cursor_env} = Env.expand(code, "foo.ex")
    cursor_env
  end

  defp tagged_code(source) do
    source
    |> Code.string_to_quoted!()
    |> Macro.postwalk(fn
      {:__cursor__, meta, [id]} -> {:__cursor__, Keyword.put(meta, :cursor_id, id), []}
      node -> node
    end)
  end
end
