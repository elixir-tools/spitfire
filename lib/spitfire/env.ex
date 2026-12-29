defmodule Spitfire.Env do
  @moduledoc """
  Environment querying
  """

  @env (if function_exported?(Macro.Env, :prune_compile_info, 1) do
          %{
            Macro.Env.prune_compile_info(__ENV__)
            | line: 0,
              file: "nofile",
              module: nil,
              function: nil,
              context_modules: []
          }
        else
          %{
            __ENV__
            | line: 0,
              file: "nofile",
              module: nil,
              function: nil,
              context_modules: []
          }
        end)

  defp env, do: @env

  @typedoc "Alias for `Macro.t()`"
  @type ast :: Macro.t()

  @typedoc "A name/arity pair"
  @type func :: {atom(), arity()}

  @typedoc "A name/arity pair"
  @type macro :: {atom(), arity()}

  @typedoc "The expansion state. Contains a total listing of local functions, macros, and module attributes."
  @type state :: %{
          functions: [func()],
          macros: [macro()],
          attrs: [String.t()]
        }
  @typedoc "The environment"
  @type env :: %{
          functions: [{module(), [func()]}],
          macros: [{module(), [macro()]}],
          attrs: [String.t()],
          behaviours: [module()],
          variables: [atom()]
        }

  @typedoc "The environment at the cursor position"
  @type cursor_env :: env()

  @typedoc "An identifier read from a cursor node's `:cursor_id` metadata"
  @type cursor_id :: term()

  @typedoc "Environments at tagged cursor positions"
  @type cursor_envs :: %{optional(cursor_id()) => cursor_env()}

  @typedoc "The environment after expanding the entire syntax tree"
  @type final_env :: env()

  @doc """
  Expands the environment of the given AST.

  In order to get the environment at the given cursor position, `expand/2` expects to find a `__cursor__()` node
  inside the AST to indicate where the cursor is.

  This can be achieved by passing your code fragment (meaning, a string of your code from the top to where the cursor is) to `Spitfire.container_cursor_to_quoted/1`, and then passing that to `expand/2`.

  Please see the tests for example usage.
  """
  @spec expand(Macro.t(), String.t()) ::
          {ast :: ast(), final_state :: state(), final_env :: final_env(), cursor_env :: cursor_env()}
  def expand(ast, file) do
    {ast, state, final_env, reversed_cursor_envs} = do_expand(ast, file, Macro.Env)
    {_, cursor_state, cursor_env} = List.first(reversed_cursor_envs, {:default, %{}, env()})
    {ast, state, final_env, normalize_cursor_env(cursor_state, cursor_env, state)}
  end

  @doc """
  Expands the environment of the given AST and returns an environment for every
  tagged `__cursor__()` node.

  Cursor IDs come from the node's `:cursor_id` metadata. Untagged cursors use
  `:default`, and duplicate IDs use the last cursor encountered.

  The third argument may provide a module implementing the `Macro.Env` expansion API.
  """
  @spec expand_with_cursor_envs(ast(), String.t(), module()) ::
          {ast(), state(), final_env(), cursor_envs()}
  def expand_with_cursor_envs(ast, file, macro_env \\ Macro.Env) do
    {ast, state, final_env, reversed_cursor_envs} = do_expand(ast, file, macro_env)

    cursor_envs =
      for {id, cursor_state, cursor_env} <- Enum.reverse(reversed_cursor_envs), into: %{} do
        {id, normalize_cursor_env(cursor_state, cursor_env, state)}
      end

    {ast, state, final_env, cursor_envs}
  end

  defp do_expand(ast, file, macro_env) do
    env = env()

    {ast, state, final_env} =
      expand(
        ast,
        %{functions: %{}, macros: %{}, attrs: [], behaviours: [], cursor_envs: [], macro_env: macro_env},
        %{env | file: file}
      )

    {reversed_cursor_envs, state} = Map.pop!(state, :cursor_envs)
    {_macro_env, state} = Map.pop!(state, :macro_env)
    {_behaviours, state} = Map.pop!(state, :behaviours)
    state = update_in(state.attrs, &Keyword.values/1)
    {ast, state, final_env, reversed_cursor_envs}
  end

  defp normalize_cursor_env(cursor_state, cursor_env, final_state) do
    Map.merge(
      Map.from_struct(cursor_env),
      %{
        functions:
          Enum.filter(Map.get(final_state, :functions, []), fn {module, _} -> module == cursor_env.module end) ++
            cursor_env.functions,
        macros:
          Enum.filter(Map.get(final_state, :macros, []), fn {module, _} -> module == cursor_env.module end) ++
            cursor_env.macros,
        attrs:
          for({module, attr} <- Map.get(cursor_state, :attrs, []), module == cursor_env.module, uniq: true, do: attr),
        behaviours:
          for(
            {module, behaviour} <- Map.get(cursor_state, :behaviours, []),
            module == cursor_env.module,
            uniq: true,
            do: behaviour
          ),
        variables: for({{name, nil}, _version} <- Enum.sort_by(cursor_env.versioned_vars, &elem(&1, 1)), do: name)
      }
    )
  end

  defp expand({:__cursor__, meta, _} = node, state, env) do
    id = Keyword.get(meta, :cursor_id, :default)
    cursor_state = Map.drop(state, [:cursor_envs, :macro_env])
    state = update_in(state.cursor_envs, &[{id, cursor_state, env} | &1])
    {node, state, env}
  end

  defp expand({:@, _, [{:__cursor__, meta, args}]} = node, state, env) do
    {_, state, env} = expand({:__cursor__, meta, args}, state, env)
    {node, state, env}
  end

  defp expand([_ | _] = list, state, env) do
    expand_list(list, state, env)
  end

  defp expand({left, right}, state, env) do
    {left, state, env} = expand(left, state, env)
    {right, state, env} = expand(right, state, env)
    {{left, right}, state, env}
  end

  defp expand({:{}, meta, args}, state, env) do
    {args, state, env} = expand_list(args, state, env)
    {{:{}, meta, args}, state, env}
  end

  defp expand({:%{}, meta, args}, state, env) do
    {args, state, env} = expand_list(args, state, env)
    {{:%{}, meta, args}, state, env}
  end

  defp expand({:|, meta, [left, right]}, state, env) do
    {left, state, env} = expand(left, state, env)
    {right, state, env} = expand(right, state, env)
    {{:|, meta, [left, right]}, state, env}
  end

  defp expand({:<<>>, meta, args}, state, env) do
    {args, state, env} = expand_list(args, state, env)
    {{:<<>>, meta, args}, state, env}
  end

  ## __block__

  defp expand({:__block__, _, list}, state, env) do
    expand_list(list, state, env)
  end

  ## __aliases__

  defp expand({:__aliases__, meta, [head | tail] = list}, state, env) do
    case state.macro_env.expand_alias(env, meta, list, trace: false) do
      {:alias, alias} ->
        # A compiler may want to emit a :local_function trace in here.
        # Elixir also warns on easy to confuse aliases, such as True/False/Nil.
        {alias, state, env}

      :error ->
        {head, state, env} = expand(head, state, env)

        if is_atom(head) do
          # A compiler may want to emit a :local_function trace in here.
          {Module.concat([head | tail]), state, env}
        else
          {{:__aliases__, meta, [head | tail]}, state, env}
        end
    end
  end

  ## require, alias, import
  # Those are the main special forms and they require some care.
  #
  # First of all, if __aliases__ is changed to emit traces (which a
  # custom compiler should), we should not emit traces when expanding
  # the first argument of require/alias/import.
  #
  # Second, we must never expand the alias in `:as`. This is handled
  # below.

  defp expand({form, meta, [arg]}, state, env) when form in [:require, :alias, :import] do
    expand({form, meta, [arg, []]}, state, env)
  end

  defp expand({form, meta, [{{:., _, [base, :{}]}, _, refs} = arg, opts]}, state, env)
       when form in [:require, :alias, :import] do
    {base, state, env} = expand(base, state, env)

    if is_atom(base) do
      directives =
        for ref <- refs do
          case ref do
            {:__aliases__, _, [head | _] = segments} when is_atom(head) ->
              {form, meta, [Module.concat([base | segments]), opts]}

            ref when is_atom(ref) ->
              {form, meta, [Module.concat(base, ref), opts]}

            ref ->
              ref
          end
        end

      expand({:__block__, [], directives}, state, env)
    else
      {{form, meta, [arg, opts]}, state, env}
    end
  end

  defp expand({:alias, meta, [arg, opts]} = node, state, env) do
    {arg, state, env} = expand(arg, state, env)
    {opts, state, env} = expand_directive_opts(opts, state, env)

    if is_atom(arg) do
      # An actual compiler would raise if the alias fails.
      case state.macro_env.define_alias(env, meta, arg, [trace: false] ++ opts) do
        {:ok, env} -> {arg, state, env}
        {:error, _} -> {arg, state, env}
      end
    else
      {node, state, env}
    end
  end

  defp expand({:require, meta, [arg, opts]} = node, state, env) do
    {arg, state, env} = expand(arg, state, env)
    {opts, state, env} = expand_directive_opts(opts, state, env)

    if is_atom(arg) do
      # An actual compiler would raise if the module is not defined or if the require fails.
      case state.macro_env.define_require(env, meta, arg, [trace: false] ++ opts) do
        {:ok, env} -> {arg, state, env}
        {:error, _} -> {arg, state, env}
      end
    else
      {node, state, env}
    end
  end

  defp expand({:import, meta, [arg, opts]} = node, state, env) do
    {arg, state, env} = expand(arg, state, env)
    {opts, state, env} = expand_directive_opts(opts, state, env)

    if is_atom(arg) do
      # An actual compiler would raise if the module is not defined or if the import fails.
      with true <- Code.ensure_loaded?(arg),
           {:ok, env} <- state.macro_env.define_import(env, meta, arg, [trace: false] ++ opts) do
        {arg, state, env}
      else
        _ -> {arg, state, env}
      end
    else
      {node, state, env}
    end
  end

  ## =/2
  # We include = as an example of how we could handle variables.
  # For example, if you want to store where variables are defined,
  # you would collect this information in expand_pattern/3 and
  # invoke it from all relevant places (such as case, cond, try, etc).

  defp expand({match, meta, [left, right]}, state, env) when match in [:=, :<-] do
    # the right side can't see the variables that the left side binds
    {right, state, env} = expand(right, state, env)
    {left, state, env} = expand_pattern(left, state, env)
    {{match, meta, [left, right]}, state, env}
  end

  ## quote/1, quote/2
  # We need to expand options and look inside unquote/unquote_splicing.
  # A custom compiler may want to raise on this special form (for example),
  # quoted expressions make no sense if you are writing a language that
  # compiles to C.

  defp expand({:quote, _, [opts]}, state, env) when is_list(opts) do
    {block, opts} = Keyword.pop(opts, :do)
    {_opts, state, env} = expand(opts, state, env)
    expand_quote(block, state, env)
  end

  defp expand({:quote, _, [opts, block_opts]}, state, env) when is_list(block_opts) do
    {_opts, state, env} = expand(opts, state, env)
    expand_quote(Keyword.get(block_opts, :do), state, env)
  end

  ## Pin operator
  # It only appears inside match and it disables the match behaviour.

  defp expand({:^, meta, [arg]}, state, %{context: context} = env) do
    {arg, state, env} = expand(arg, state, %{env | context: nil})
    {{:^, meta, [arg]}, state, %{env | context: context}}
  end

  defp expand({:->, _, [params, block]}, state, env) do
    {_, state, penv} =
      for p <- params, reduce: {nil, state, env} do
        {_, state, penv} ->
          expand_pattern(p, state, penv)
      end

    {res, state, _env} = expand(block, state, penv)
    {res, state, env}
  end

  ## Remote call

  defp expand({{:., dot_meta, [module, fun]}, meta, args}, state, env) when is_atom(fun) and is_list(args) do
    {module, state, env} = expand(module, state, env)
    arity = length(args)

    if is_atom(module) do
      case state.macro_env.expand_require(env, meta, module, fun, arity,
             trace: false,
             check_deprecations: false
           ) do
        {:macro, module, callback} ->
          meta |> expand_macro(module, fun, args, callback, state, env) |> keep_cursor(args, state, env)

        :error ->
          expand_remote(meta, module, fun, args, state, env)
      end
    else
      {args, state, env} = expand_list(args, state, env)
      {{{:., dot_meta, [module, fun]}, meta, args}, state, env}
    end
  end

  # self calling anonymous function

  defp expand({{:., dot_meta, [func]}, meta, args}, state, env) when is_list(args) do
    {func, state, _env} = expand(func, state, env)
    {args, state, env} = expand_list(args, state, env)
    {{{:., dot_meta, [func]}, meta, args}, state, env}
  end

  defp expand({:in, meta, [left, right]}, state, %{context: :match} = env) do
    {left, state, env} = expand_pattern(left, state, env)
    {{:in, meta, [left, right]}, state, env}
  end

  # binary in <<foo::binary>> is not a variable
  defp expand({:"::", meta, [left, right]}, state, %{context: :match} = env) do
    {right, state, _env} = expand(right, state, %{env | context: nil})
    {left, state, env} = expand(left, state, env)
    {{:"::", meta, [left, right]}, state, env}
  end

  ## Imported or local call

  defp expand({fun, meta, args}, state, env) when is_atom(fun) and is_list(args) do
    arity = length(args)

    # For language servers, we don't want to emit traces, nor expand local macros,
    # nor print deprecation warnings. Compilers likely want those set to true.
    case state.macro_env.expand_import(env, meta, fun, arity,
           trace: false,
           allow_locals: false,
           check_deprecations: false
         ) do
      {:macro, module, callback} ->
        meta |> expand_macro(module, fun, args, callback, state, env) |> keep_cursor(args, state, env)

      {:function, module, fun} ->
        expand_remote(meta, module, fun, args, state, env)

      {:error, _} ->
        expand_local(meta, fun, args, state, env)
    end
  end

  ## __MODULE__, __DIR__, __ENV__, __CALLER__
  # A custom compiler may want to raise.

  defp expand({:__MODULE__, _, ctx}, state, env) when is_atom(ctx) do
    {env.module, state, env}
  end

  defp expand({:__DIR__, _, ctx}, state, env) when is_atom(ctx) do
    {Path.dirname(env.file), state, env}
  end

  defp expand({:__ENV__, _, ctx}, state, env) when is_atom(ctx) do
    {Macro.escape(env), state, env}
  end

  defp expand({:__CALLER__, _, ctx} = ast, state, env) when is_atom(ctx) do
    {ast, state, env}
  end

  ## var
  # For the language server, we only want to capture definitions,
  # we don't care when they are used.

  defp expand({:_, _meta, ctx} = ast, state, env) when is_atom(ctx) do
    {ast, state, env}
  end

  defp expand({var, meta, ctx} = ast, state, %{context: :match} = env) when is_atom(var) and is_atom(ctx) do
    ctx = Keyword.get(meta, :context, ctx)
    vv = Map.put_new(env.versioned_vars, {var, ctx}, map_size(env.versioned_vars))

    {ast, state, %{env | versioned_vars: vv}}
  end

  ## Fallback

  defp expand(ast, state, env) do
    {ast, state, env}
  end

  ## Macro handling

  # This is going to be the function where you will intercept expansions
  # and attach custom behaviour. As an example, we will capture the module
  # definition, fully replacing the actual implementation. You could also
  # use this to capture module attributes (optionally delegating to the actual
  # implementation), function expansion, and more.
  defp expand_macro(_meta, Kernel, :defmodule, [alias, [{_, block}]], _callback, state, env) do
    {expanded, state, env} = expand(alias, state, env)

    if is_atom(expanded) do
      {full, env} = alias_defmodule(alias, expanded, env, state.macro_env)
      env = %{env | context_modules: [full | env.context_modules]}

      # The env inside the block is discarded.
      {result, state, _env} = expand(block, state, %{env | module: full, function: nil})
      {result, state, env}
    else
      # If we don't know the module name, do we still want to expand it here?
      # Perhaps it would be useful for dealing with local functions anyway?
      # But note that __MODULE__ will return nil.
      #
      # The env inside the block is discarded.
      {result, state, _env} = expand(block, state, %{env | function: nil})
      {result, state, env}
    end
  end

  defp expand_macro(meta, Kernel, :defimpl, [protocol, [for: for, do: block]], callback, state, env) do
    expand_macro(meta, Kernel, :defimpl, [protocol, [for: for], [do: block]], callback, state, env)
  end

  defp expand_macro(meta, Kernel, :defimpl, [protocol, [do: block]], callback, state, env) do
    expand_macro(meta, Kernel, :defimpl, [protocol, [for: env.module], [do: block]], callback, state, env)
  end

  defp expand_macro(meta, Kernel, :defimpl, [protocol, [for: for], [do: block]] = args, callback, state, env) do
    {protocol, state, env} = expand(protocol, state, env)
    {for, state, env} = expand(for, state, env)

    # for: [Foo, Bar] defines a module for each, so the cursor is in all of them
    for = for |> List.wrap() |> List.first()

    if is_atom(protocol) and is_atom(for) do
      block = {:__block__, [], [{:@, meta, [{:behaviour, meta, [protocol]}]}, block]}
      expand_macro(meta, Kernel, :defmodule, [Module.concat(protocol, for), [do: block]], callback, state, env)
    else
      expand_macro_callback(meta, Kernel, :defimpl, args, callback, state, env)
    end
  end

  defp expand_macro(_meta, Kernel, type, args, _callback, state, env)
       when type in [:def, :defp, :defmacro, :defmacrop, :defguard, :defguardp] do
    # extract the name, params, guards, and blocks
    {name, params, guards, blocks} =
      case args do
        [{:when, _, [{name, _, params} | guards]} | maybe_blocks] ->
          {name, params, guards, maybe_blocks}

        [{name, _, params} | maybe_blocks] ->
          {name, params, [], maybe_blocks}
      end

    blocks = List.first(blocks, [])

    # params is nil or a module in def foo, do: :ok
    params = if is_list(params), do: params, else: []

    # the variables of the module are only visible in a function through unquote
    fenv = if unquote?(args), do: env, else: %{env | versioned_vars: %{}}
    arity = length(params)
    fenv = %{fenv | function: {if(is_atom(name), do: name, else: :__unknown__), arity}}

    # collect the environment from the parameters
    # parameters are always patterns
    {_, state, penv} =
      for p <- params, reduce: {nil, state, fenv} do
        {_, state, penv} ->
          expand_pattern(p, state, penv)
      end

    # expand guards, which includes the env from params
    {_, state, _} =
      for guard <- List.wrap(guards), reduce: {nil, state, penv} do
        {_, state, env} ->
          expand(guard, state, env)
      end

    # expand the blocks, there could be `:do`, `:after`, `:catch`, etc
    {blocks, state} =
      for {type, block} <- List.wrap(blocks), reduce: {[], state} do
        {acc, state} ->
          {res, state, _env} = expand(block, state, penv)
          {[{type, res} | acc], state}
      end

    # determine which key to save this function in state
    state_key =
      case type do
        type when type in [:def, :defp] -> :functions
        type when type in [:defmacro, :defmacrop, :defguard, :defguardp] -> :macros
      end

    funcs =
      if is_atom(name) do
        defaults = Enum.count(params, &match?({:\\, _, _}, &1))
        defined = for arity <- arity..(arity - defaults)//-1, do: {name, arity}
        Map.update(state[state_key], env.module, defined, &Enum.uniq(defined ++ &1))
      else
        state[state_key]
      end

    {Enum.reverse(blocks), put_in(state[state_key], funcs), env}
  end

  defp expand_macro(meta, Kernel, :@, [{name, _, p}] = args, callback, state, env) when is_list(p) do
    state = update_in(state.attrs, &[{env.module, to_string(name)} | &1])
    state = if name == :behaviour, do: add_behaviour(p, state, env), else: state
    expand_macro_callback(meta, Kernel, :@, args, callback, state, env)
  end

  defp expand_macro(meta, Kernel, :@, args, _callback, state, env) do
    {{:@, meta, args}, state, env}
  end

  defp expand_macro(meta, module, fun, args, callback, state, env) do
    expand_macro_callback(meta, module, fun, args, callback, state, env)
  end

  defp add_behaviour([behaviour], state, env) do
    case expand(behaviour, state, env) do
      {behaviour, state, _env} when is_atom(behaviour) ->
        update_in(state.behaviours, &[{env.module, behaviour} | &1])

      _ ->
        state
    end
  end

  defp add_behaviour(_args, state, _env), do: state

  defp expand_macro_callback(meta, module, fun, args, callback, state, env) do
    callback.(meta, args)
  catch
    :throw, other ->
      throw(other)

    :error, _error ->
      expand_remote(meta, module, fun, args, state, env)
  else
    ast ->
      ast |> inline_bound_quotes() |> expand(state, env)
  end

  # Macros such as `ExUnit.Callbacks.setup/2` escape their block, bind it with
  # `bind_quoted` and define a function with it:
  #
  #     block = {:__block__, [], [...]}
  #     defp unquote(name)(unquote(context)), unquote(block)
  #
  # We put the code of the block back where it is unquoted.
  defp inline_bound_quotes({:__block__, meta, [_, _ | _] = exprs}) do
    {bindings, body} =
      Enum.split_while(exprs, &match?({:=, _, [{name, _, ctx}, _]} when is_atom(name) and is_atom(ctx), &1))

    values = Map.new(bindings, fn {:=, _, [{name, _, ctx}, value]} -> {{name, ctx}, unescape(value)} end)

    body =
      Macro.prewalk(body, fn
        {:unquote, _, [{name, _, ctx}]} = node when is_atom(name) and is_atom(ctx) ->
          Map.get(values, {name, ctx}, node)

        node ->
          node
      end)

    {:__block__, meta, bindings ++ body}
  end

  defp inline_bound_quotes(ast), do: ast

  # the reverse of Macro.escape/2
  defp unescape({:{}, _, elements}) when is_list(elements), do: elements |> unescape() |> List.to_tuple()
  defp unescape({left, right}), do: {unescape(left), unescape(right)}
  defp unescape([head | tail]), do: [unescape(head) | unescape(tail)]
  defp unescape(ast), do: ast

  ## defmodule helpers
  # defmodule automatically defines aliases, we need to mirror this feature here.

  # defmodule Elixir.Alias
  defp alias_defmodule({:__aliases__, _, [:"Elixir", _ | _]}, module, env, _macro_env), do: {module, env}

  # defmodule Alias in root
  defp alias_defmodule({:__aliases__, _, _}, module, %{module: nil} = env, _macro_env), do: {module, env}

  # defmodule Alias nested
  defp alias_defmodule({:__aliases__, meta, [h | t]}, _module, env, macro_env) when is_atom(h) do
    module = Module.concat([env.module, h])
    alias = String.to_atom("Elixir." <> Atom.to_string(h))
    {:ok, env} = macro_env.define_alias(env, meta, module, as: alias, trace: false)

    case t do
      [] -> {module, env}
      _ -> {String.to_atom(Enum.join([module | t], ".")), env}
    end
  end

  # defmodule _
  defp alias_defmodule(_raw, module, env, _macro_env) do
    {module, env}
  end

  ## Helpers

  # macros can drop the argument with the cursor, so we expand it on its own
  defp keep_cursor({_, %{cursor_envs: cursor_envs}, _} = expanded, args, %{cursor_envs: cursor_envs} = state, env) do
    case Macro.path(args, &match?({:__cursor__, _, _}, &1)) do
      [cursor | _] -> expand(cursor, state, env)
      nil -> expanded
    end
  end

  defp keep_cursor(expanded, _args, _state, _env), do: expanded

  defp expand_remote(meta, module, fun, args, state, env) do
    # A compiler may want to emit a :remote_function trace in here.
    {args, state, env} = expand_list(args, state, env)
    {{{:., meta, [module, fun]}, meta, args}, state, env}
  end

  defp expand_local(_meta, fun, args, state, env) when fun in [:for, :with] do
    {params, blocks} =
      Enum.split_while(args, fn
        [{:do, _} | _] -> false
        _ -> true
      end)

    # generators and matches bind their left side, filters bind nothing
    {_, state, penv} =
      for p <- params, reduce: {nil, state, env} do
        {_, state, penv} ->
          expand(p, state, penv)
      end

    {blocks, state} =
      for {type, block} <- List.first(blocks, []), reduce: {[], state} do
        {acc, state} ->
          env =
            if type == :do do
              penv
            else
              env
            end

          {res, state, _env} = expand(block, state, env)
          {[{type, res} | acc], state}
      end

    {blocks, state, env}
  end

  # the variables of each block of a try stay in that block
  defp expand_local(meta, :try, [blocks], state, env) when is_list(blocks) do
    {blocks, state} =
      for {type, block} <- blocks, reduce: {[], state} do
        {acc, state} ->
          {res, state, _env} = expand(block, state, env)
          {[{type, res} | acc], state}
      end

    {{:try, meta, [Enum.reverse(blocks)]}, state, env}
  end

  defp expand_local(meta, fun, args, state, env) do
    # A compiler may want to emit a :local_function trace in here.
    {args, state, env} = expand_list(args, state, env)
    {{fun, meta, args}, state, env}
  end

  defp unquote?(ast) do
    {_ast, unquote?} =
      Macro.prewalk(ast, false, fn
        {form, _, _} = node, _unquote? when form in [:unquote, :unquote_splicing] -> {node, true}
        node, unquote? -> {node, unquote?}
      end)

    unquote?
  end

  defp expand_pattern(pattern, state, %{context: context} = env) do
    {pattern, state, env} = expand(pattern, state, %{env | context: :match})
    {pattern, state, %{env | context: context}}
  end

  defp expand_directive_opts(opts, state, env) do
    opts =
      Keyword.replace_lazy(opts, :as, fn
        {:__aliases__, _, list} -> Module.concat(list)
        other -> other
      end)

    expand(opts, state, env)
  end

  defp expand_list(ast, state, env), do: expand_list(ast, state, env, [])

  defp expand_list([], state, env, acc) do
    {Enum.reverse(acc), state, env}
  end

  defp expand_list([h | t], state, env, acc) do
    {h, state, env} = expand(h, state, env)
    expand_list(t, state, env, [h | acc])
  end

  # The variables of quoted code are not those of the function around it, and
  # what it defines belongs to the module that runs it.
  defp expand_quote(ast, state, env) do
    if quoted_cursor?(ast) do
      {_ast, %{cursor_envs: cursor_envs}, _env} = expand(ast, state, %{env | versioned_vars: %{}})
      {ast, %{state | cursor_envs: cursor_envs}, env}
    else
      expand_unquotes(ast, state, env)
    end
  end

  defp quoted_cursor?(ast) do
    {_ast, cursor?} =
      Macro.prewalk(ast, false, fn
        {:__cursor__, _, _} = node, _cursor? -> {node, true}
        {unquote, _, [_]}, cursor? when unquote in [:unquote, :unquote_splicing] -> {:ok, cursor?}
        node, cursor? -> {node, cursor?}
      end)

    cursor?
  end

  defp expand_unquotes(ast, state, env) do
    {_, {state, env}} =
      Macro.prewalk(ast, {state, env}, fn
        # We need to traverse inside unquotes
        {unquote, _, [expr]}, {state, env} when unquote in [:unquote, :unquote_splicing] ->
          {_expr, state, env} = expand(expr, state, env)
          {:ok, {state, env}}

        # If we find a quote inside a quote, we stop traversing it
        {:quote, _, [_]}, acc ->
          {:ok, acc}

        {:quote, _, [_, _]}, acc ->
          {:ok, acc}

        # Otherwise we go on
        node, acc ->
          {node, acc}
      end)

    {ast, state, env}
  end
end
