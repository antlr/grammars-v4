local Box = record<T>
   value: T
end

local function wrap<T>(v: T): Box<T>
   return {value = v}
end
