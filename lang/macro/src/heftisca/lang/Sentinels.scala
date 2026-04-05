package heftisca.lang

// マクロが認識するセンチネル — lang { ... } の外で呼ぶと例外
def break: Nothing    = throw UnsupportedOperationException("macro sentinel: break")
def continue: Nothing = throw UnsupportedOperationException("macro sentinel: continue")
