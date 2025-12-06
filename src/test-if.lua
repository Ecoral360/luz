local luzdbg = require("luz:debug")

print("Running Lua if-statement tests...\n")

local pass, fail = 0, 0
local function check(label, condition)
  if condition then
    pass = pass + 1
  else
    fail = fail + 1
    print("❌ FAIL:", label)
  end
end

----------------------------------------------------------
-- 1. Basic single-branch `if`
----------------------------------------------------------
do
  local x = 1
  if x == 1 then x = 2 end
  check("basic if true branch", x == 2)

  x = 1
  if x == 2 then x = 3 end
  check("basic if false branch", x == 1)
end

----------------------------------------------------------
-- 2. `if ... else`
----------------------------------------------------------
do
  local y
  if false then y = "wrong" else y = "right" end
  check("if-else false branch", y == "right")

  y = nil
  if true then y = "ok" else y = "fail" end
  check("if-else true branch", y == "ok")
end

----------------------------------------------------------
-- 3. `if ... elseif ... else`
----------------------------------------------------------
do
  local z
  if false then z = 1
  elseif false then z = 2
  elseif true then z = 3
  else z = 4
  end
  check("elseif picks correct middle branch", z == 3)

  z = nil
  if false then z = 1
  elseif false then z = 2
  else z = 5 end
  check("elseif final else branch", z == 5)

  z = nil
  if true then z = 7
  elseif true then z = 8
  else z = 9 end
  check("elseif skips rest after true branch", z == 7)
end

----------------------------------------------------------
-- 4. Truthy / falsy edge cases
----------------------------------------------------------
do
  local function truthy(val)
    if val then return true else return false end
  end

  check("nil is false", not truthy(nil))
  check("false is false", not truthy(false))
  check("0 is true", truthy(0))
  check("empty string is true", truthy(""))
  check("table is true", truthy({}))
  check("function is true", truthy(function() end))
end

----------------------------------------------------------
-- 5. Nested if statements
----------------------------------------------------------
do
  local x = 0
  if true then
    if true then
      x = 1
    end
  end
  check("nested if both true", x == 1)

  local y = 0
  if true then
    if false then y = 2 else y = 3 end
  end
  check("nested if inner false else branch", y == 3)
end

----------------------------------------------------------
-- 6. If with local variable scope
----------------------------------------------------------
do
  local result = "unset"
  if true then
    local tmp = 123
    result = tmp
  end
  check("local inside if is scoped correctly", result == 123)

  local visibleOutside = "ok"
  if true then
    local hidden = "no"
  end
  check("local inside if is not visible outside", visibleOutside == "ok")
  check("hidden variable not leaked", _G.hidden == nil)
end

----------------------------------------------------------
-- 7. If with return / control flow
----------------------------------------------------------
do
  local function test1(v)
    if v then return "yes" end
    return "no"
  end

  check("if-return true", test1(true) == "yes")
  check("if-return false", test1(false) == "no")

  local function test2(v)
    if v == 1 then
      return "one"
    elseif v == 2 then
      return "two"
    else
      return "other"
    end
  end
  check("elseif return chain", test2(2) == "two")
  check("else return chain", test2(10) == "other")
end

----------------------------------------------------------
-- 8. If with complex expressions
----------------------------------------------------------
do
  local a, b = 3, 5
  local r
  if (a < b) and (b > 2) then
    r = "ok"
  end
  luzdbg.scope.instructions(20, 20)
  check("if with complex boolean expr", r == "ok")
end

----------------------------------------------------------
-- 9. Side effects & short-circuiting
----------------------------------------------------------
do
  local calls = 0
  local function inc() calls = calls + 1; return true end

  if true or inc() then end
  check("short-circuit skips second operand", calls == 0)

  if false or inc() then end
  check("short-circuit forces second operand", calls == 1)

  calls = 0
  if false and inc() then end
  check("false and short-circuit skip", calls == 0)
end

----------------------------------------------------------
-- 10. Empty branches (syntactically valid no-ops)
----------------------------------------------------------
do
  local v = 0
  if false then
    -- nothing
  else
    v = 1
  end
  check("empty if branch executes fine", v == 1)
end

----------------------------------------------------------
-- 11. Multiple nested elseif chains
----------------------------------------------------------
do
  local function classify(n)
    if n < 0 then
      return "neg"
    elseif n == 0 then
      return "zero"
    elseif n < 10 then
      return "small"
    else
      return "big"
    end
  end

  check("elseif first condition", classify(-1) == "neg")
  check("elseif middle condition", classify(0) == "zero")
  check("elseif small branch", classify(5) == "small")
  check("elseif final else", classify(15) == "big")
end

----------------------------------------------------------
-- 12. If in a single line (syntactically minimal)
----------------------------------------------------------
do
  local x = 0
  if true then x = 1 end
  check("single-line if works", x == 1)
end

----------------------------------------------------------
-- 13. Nested else-if within else block
----------------------------------------------------------
do
  local x = 0
  if false then
    x = 1
  else
    if true then
      x = 2
    end
  end
  check("nested if in else branch", x == 2)
end

----------------------------------------------------------
-- Summary
----------------------------------------------------------
print(("\n✅ Passed: %d   ❌ Failed: %d"):format(pass, fail))
if fail > 0 then os.exit(1) end

