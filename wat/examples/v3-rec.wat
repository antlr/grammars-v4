(module
  (rec
    (type $node (struct (field (mut (ref null $node))))))
  (func $empty (result (ref $node))
    ref.null $node
    struct.new $node))
