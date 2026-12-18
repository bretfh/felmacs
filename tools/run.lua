-- Use the same Fennel module to compile the addons, run the TTY and ship
-- the in-game evaluator. A separate fennel executable isn't required.
assert(_VERSION == "Lua 5.1", "Felmacs needs Lua 5.1 (set LUA=/path/to/lua5.1)")
local path = table.remove(arg, 1)
local fennel = dofile(path)
assert(type(fennel) == "table" and fennel.compileString and fennel.scope,
       "FENNEL_LUA must point to the standalone fennel.lua library")
package.loaded.fennel = fennel

if arg[1] == "--check" then
  print(_VERSION .. ", Fennel " .. fennel.version .. " (" .. path .. ")")
elseif arg[1] == "--compile" then
  local source, extra = arg[2], arg[3] or ""
  local file = assert(io.open(source, "rb"))
  local text = file:read("*a")
  file:close()
  local globals = {}
  for name in pairs(_G) do globals[#globals + 1] = name end
  for name in extra:gmatch("[^,]+") do globals[#globals + 1] = name end
  local code = fennel.compileString(text, {filename = source, allowedGlobals = arg[3] and globals})
  io.write(code, "\n")
elseif arg[1] == "--bundle" then
  table.remove(arg, 1)
  fennel.dofile("tools/pkg.fnl")
else
  table.insert(arg, 1, ".")
  local stub = fennel.dofile("tools/wow-stub.fnl")
  fennel.dofile("tools/felmacs.fnl", {}, stub, fennel)
end
