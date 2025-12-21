from platform import node
import ply.lex as lex
import ply.yacc as yacc
import ast as py_ast 
import sys

# ==========================================
# 1. ANÁLISE LÉXICA (Tokens)
# ==========================================

tokens = (
    'IF', 'DEFUN', 'PRINT', 'READ',          # I/O e Controle
    'CAR', 'CDR', 'CONS', 'LIST',            # Listas
    'ISNULL', 'NOT', 'AND', 'OR',            # Lógica
    'EQ', 'NE', 'LT', 'LE', 'GT', 'GE',      # Comparação
    'PLUS', 'MINUS', 'TIMES', 'DIVIDE', 'MOD', # Aritmética
    'LPAREN', 'RPAREN',                      # Delimitadores
    'NUM', 'ID', 'STRING', 'NIL', 'TRUE'     # Tipos de Dados
)

t_LPAREN  = r'\('
t_RPAREN  = r'\)'
t_ignore  = ' \t\n'

# Tratamento de Strings "texto"
def t_STRING(t):
    r'\"([^\\\n]|(\\.))*?\"'
    t.value = t.value[1:-1] # Remove as aspas
    return t

# Ignora comentários (começando com ;)
def t_ignore_COMMENT(t):
    r';.*'
    pass

def t_ID(t):
    r'[a-zA-Z_+\-*/=<>\?][a-zA-Z0-9_+\-*/=<>\?%]*' # Aceita hífens e interrogações (ex: null?)
    reserved = {
        'defun': 'DEFUN',
        'print': 'PRINT', 
        'read': 'READ',
        'null?': 'ISNULL', 
        'not': 'NOT', 
        'and': 'AND', 
        'or': 'OR',
        'eq': 'EQ',
        'nil': 'NIL', 
        't': 'TRUE'
    }
    t.type = reserved.get(t.value, 'ID')
    return t

def t_NUM(t):
    r'\d+'
    t.value = int(t.value)
    return t

def t_error(t):
    print(f"Erro Léxico: Caractere ilegal '{t.value[0]}'")
    t.lexer.skip(1)

def run_lexer(code):
    lexer = lex.lex()
    lexer.input(code)
    return [tok for tok in lexer]

# 2. ANÁLISE SINTÁTICA (Parser)


class ASTNode: pass

class Number(ASTNode):
    def __init__(self, val): self.val = val
    def __repr__(self): return str(self.val)

class String(ASTNode):
    def __init__(self, val): self.val = val
    def __repr__(self): return f'"{self.val}"'

class Symbol(ASTNode):
    def __init__(self, name): self.name = name
    def __repr__(self): return self.name

class List(ASTNode):
    def __init__(self, elements): self.elements = elements
    def __repr__(self): return f"({', '.join(map(str, self.elements))})"

class Nil(ASTNode):
    def __repr__(self): return "nil"

def p_program(p):
    '''program : expr_list'''
    p[0] = p[1]

def p_expr_list(p):
    '''expr_list : expr expr_list
                 | expr'''
    if len(p) == 3: p[0] = [p[1]] + p[2]
    else: p[0] = [p[1]]

def p_expr_defun(p):
    '''expr : LPAREN DEFUN ID LPAREN params RPAREN expr RPAREN'''
    p[0] = DefunNode(p[3], p[5], p[7])

def p_params_multiple(p):
    '''params : params ID'''
    p[0] = p[1] + [p[2]]

def p_params_single(p):
    '''params : ID'''
    p[0] = [p[1]]

def p_params_empty(p):
    '''params :'''
    p[0] = []

def p_expr_atom(p):
    '''expr : NUM
            | STRING
            | ID
            | NIL
            | TRUE
            | ISNULL
            | EQ'''
    if isinstance(p[1], int): p[0] = Number(p[1])
    elif isinstance(p[1], str) and p.slice[1].type == 'STRING': p[0] = String(p[1])
    elif p.slice[1].type == 'NIL': p[0] = Nil()
    elif p.slice[1].type == 'TRUE': p[0] = Symbol('t')
    elif p.slice[1].type == 'ISNULL': p[0] = Symbol('null?')
    elif p.slice[1].type == 'EQ': p[0] = Symbol('eq')
    else: p[0] = Symbol(p[1])

def p_expr_list_struct(p):
    '''expr : LPAREN elements RPAREN'''
    p[0] = List(p[2])

def p_elements(p):
    '''elements : expr elements
                | empty'''
    if len(p) == 3: p[0] = [p[1]] + p[2]
    else: p[0] = []

def p_empty(p):
    'empty :'
    pass

def p_error(p):
    if p: print(f"Erro de Sintaxe no token '{p.value}'")
    else: print("Erro de Sintaxe: Fim inesperado")

def run_parser(code):
    lexer = lex.lex()
    parser = yacc.yacc()
    return parser.parse(code)

class DefunNode(ASTNode):
    def __init__(self, name, params, body):
        self.name = name
        self.params = params
        self.body = body

# 3. GERAÇÃO DE CÓDIGO (Compilador)

class CodeGenerator:
    def __init__(self):
        self.code = []
        self.label_counter = 0

    def new_label(self):
        self.label_counter += 1
        return f"L{self.label_counter}"

    def emit(self, op, arg=None):
        self.code.append((op, arg))

    def visit(self, node):
        if isinstance(node, DefunNode):
            self.emit('FUNC_START', node.name)
            for param in reversed(node.params):
                self.emit('STORE_ARG', param)
            self.visit(node.body)
            self.emit('RET')
            return

        if isinstance(node, Number): self.emit('PUSH', node.val)
        elif isinstance(node, String): self.emit('PUSH', node.val)
        elif isinstance(node, Nil): self.emit('PUSH_NIL')
        elif isinstance(node, Symbol):
            if node.name == 't': self.emit('PUSH', 1)
            else: self.emit('LOAD', node.name)
        
        elif isinstance(node, List):
            if not node.elements:
                self.emit('PUSH_NIL')
                return

            op_node = node.elements[0]
            args = node.elements[1:]
            op_name = op_node.name if isinstance(op_node, Symbol) else None

            # --- ESTRUTURAS DE CONTROLE ---
            if op_name == 'if':
                cond, then_b, else_b = args[0], args[1], args[2]
                lbl_else, lbl_end = self.new_label(), self.new_label()
                self.visit(cond)
                self.emit('JMP_FALSE', lbl_else)
                self.visit(then_b)
                self.emit('JMP', lbl_end)
                self.emit('LABEL', lbl_else)
                self.visit(else_b)
                self.emit('LABEL', lbl_end)

            elif op_name == 'defun':
                func_name = args[0].name
                func_args = args[1].elements
                body = args[2]

                self.emit('FUNC_START', func_name)

                for param in reversed(func_args):
                    self.emit('STORE_ARG', param.name)
                self.visit(body)
                self.emit('RET')

            # --- LÓGICA (Short-circuit) ---
            elif op_name == 'and':
                # (and A B) -> Se A falso, retorna A (falso). Se A verdadeiro, retorna B.
                lbl_false = self.new_label()
                self.visit(args[0])
                self.emit('JMP_FALSE_KEEP', lbl_false) # Pula se falso, mas mantém valor na pilha
                self.emit('POP') # Descarta o valor de A pois vamos calcular B
                self.visit(args[1])
                self.emit('LABEL', lbl_false)

            elif op_name == 'or':
                # (or A B) -> Se A verdadeiro, retorna A. Se falso, retorna B.
                lbl_true = self.new_label()
                self.visit(args[0])
                self.emit('JMP_TRUE_KEEP', lbl_true)
                self.emit('POP')
                self.visit(args[1])
                self.emit('LABEL', lbl_true)

            elif op_name == 'eq':
                self.visit(args[0])
                self.visit(args[1])
                self.emit('EQ')

            
            elif op_name == 'not':
                self.visit(args[0])
                self.emit('NOT')

            # --- FUNÇÕES NATIVAS ---
            elif op_name == 'print':
                self.visit(args[0]); self.emit('PRINT')
            elif op_name == 'read':
                self.emit('READ')
            elif op_name == 'cons':
                self.visit(args[1]); self.visit(args[0]); self.emit('CONS')
            elif op_name == 'list':
                # (list a b c) -> empilha c, b, a, depois empilha NIL, depois faz CONS 3 vezes
                self.emit('PUSH_NIL')
                for arg in args[::-1]:
                    self.visit(arg)
                    self.emit('CONS')
            elif op_name == 'car':
                self.visit(args[0]); self.emit('CAR')
            elif op_name == 'cdr':
                self.visit(args[0]); self.emit('CDR')
            elif op_name == 'null?':
                self.visit(args[0]); self.emit('IS_NULL')
            
            # --- OPERADORES MATEMÁTICOS ---
            # --- OPERADORES MATEMÁTICOS ---
            elif op_name in ['+', '*']:
                # operadores associativos n-ários
                self.visit(args[0])
                for arg in args[1:]:
                    self.visit(arg)
                    self.emit('ADD' if op_name == '+' else 'MUL')

            elif op_name in ['-', '/', '%', '=', '<', '>']:
                # operadores binários
                self.visit(args[0])
                self.visit(args[1])
                mapping = {
                    '-':'SUB',
                    '/':'DIV',
                    '%':'MOD',
                    '=':'EQ',
                    '<':'LT',
                    '>':'GT'
                }
                self.emit(mapping[op_name])


            # --- CHAMADA DE FUNÇÃO GENÉRICA ---
            elif isinstance(op_node, Symbol):
                for arg in args: 
                    self.visit(arg)
                self.emit('CALL', op_name)

    def generate(self, ast_list):
        end_label = self.new_label()

        # Pula todas as funções
        self.emit('JMP', end_label)

        # Gera código das funções
        for node in ast_list:
            if isinstance(node, DefunNode):
                self.visit(node)

        # Marca início do programa real
        self.emit('LABEL', end_label)

        # Código principal
        for node in ast_list:
            if not isinstance(node, DefunNode):
                self.visit(node)
                self.emit('PRINT_TOP')

        self.emit('HALT')
        return self.code


        for node in ast_list:
            if not isinstance(node, DefunNode):
                self.visit(node)
                self.emit('PRINT_TOP')

        self.emit('HALT')
        return self.code


# ==========================================
# 4. MÁQUINA VIRTUAL (VM)
# ==========================================

class VirtualMachine:
    def __init__(self):
        self.stack = []
        self.call_stack = []      
        self.functions = {}       
        self.frames = [{}] 
        self.pc = 0
        self.code = []
        self.labels = {}
        self.in_call = False

    def load_code(self, code_list):
        self.code = code_list
        self.labels = {}
        for i, instr in enumerate(self.code):
            if instr[0] == 'LABEL': self.labels[instr[1]] = i
            if instr[0] == 'FUNC_START': self.functions[instr[1]] = i
        self.pc = 0

    def run(self):
        while self.pc < len(self.code):
            op, arg = self.code[self.pc]

            '''print(
                f"PC={self.pc}",
                f"OP={op}",
                f"ARG={arg}",
                f"STACK={self.stack}",
                f"CALL_STACK={self.call_stack}",
                f"FRAMES={self.frames}"
            ) '''

            try:
                # --- DADOS ---
                if op == 'PUSH': self.stack.append(arg)
                elif op == 'PUSH_NIL': self.stack.append(None)
                elif op == 'POP': self.stack.pop()
                elif op == 'LOAD':
                    val = self.frames[-1].get(arg)
                    if val is None and len(self.frames) > 1: val = self.frames[0].get(arg)
                    self.stack.append(val if val is not None else 0)
                elif op == 'STORE_ARG':
                    self.frames[-1][arg] = self.stack.pop()

                # --- ARITMÉTICA ---
                elif op == 'ADD': b=self.stack.pop(); a=self.stack.pop(); self.stack.append(a+b)
                elif op == 'SUB': b=self.stack.pop(); a=self.stack.pop(); self.stack.append(a-b)
                elif op == 'MUL': b=self.stack.pop(); a=self.stack.pop(); self.stack.append(a*b)
                elif op == 'DIV': b=self.stack.pop(); a=self.stack.pop(); self.stack.append(a//b)
                elif op == 'MOD': b=self.stack.pop(); a=self.stack.pop(); self.stack.append(a%b)
                elif op == 'GT':  b=self.stack.pop(); a=self.stack.pop(); self.stack.append(1 if a > b else 0)
                elif op == 'LT':  b=self.stack.pop(); a=self.stack.pop(); self.stack.append(1 if a < b else 0)
                elif op == 'EQ':  b=self.stack.pop(); a=self.stack.pop(); self.stack.append(1 if a == b else 0)
                
                # --- LÓGICA ---
                elif op == 'NOT':
                    val = self.stack.pop()
                    self.stack.append(1 if (val is None or val == 0) else 0)

                # --- LISTAS ---
                elif op == 'CONS':
                    car = self.stack.pop(); cdr = self.stack.pop()
                    self.stack.append((car, cdr))
                elif op == 'CAR':
                    val = self.stack.pop()
                    self.stack.append(val[0] if isinstance(val, tuple) else None)
                elif op == 'CDR':
                    val = self.stack.pop()
                    self.stack.append(val[1] if isinstance(val, tuple) else None)
                elif op == 'IS_NULL':
                    val = self.stack.pop()
                    self.stack.append(1 if val is None else 0)

                # --- I/O ---
                elif op == 'PRINT':
                    val = self.stack.pop()
                    print(f"=> {val}")
                    self.stack.append(val)
                elif op == 'READ':
                    i = input("READ> ")
                    try: self.stack.append(int(i))
                    except: self.stack.append(i) # Salva como string se não for número

                # --- FLUXO ---
                elif op == 'JMP': self.pc = self.labels[arg]; continue
                
                # Jumps condicionais (Considere 0 e None como Falso)
                elif op == 'JMP_FALSE':
                    val = self.stack.pop()
                    if val == 0 or val is None: self.pc = self.labels[arg]; continue
                
                elif op == 'JMP_FALSE_KEEP': # Espia o topo, se falso pula (sem desempilhar)
                    val = self.stack[-1]
                    if val == 0 or val is None: self.pc = self.labels[arg]; continue

                elif op == 'JMP_TRUE_KEEP': # Espia o topo, se verdadeiro pula
                    val = self.stack[-1]
                    if not (val == 0 or val is None): self.pc = self.labels[arg]; continue

                # --- FUNÇÕES ---
                elif op == 'FUNC_START':
                    pass

                elif op == 'CALL':
                    if arg not in self.functions: print(f"Erro: Função '{arg}' inexistente."); return
                    self.call_stack.append(self.pc)
                    self.frames.append({})
                    self.in_call = True
                    self.pc = self.functions[arg] + 1
                    continue

                elif op == 'RET':
                    ret = self.stack.pop() if self.stack else None
                    self.frames.pop()
                    self.pc = self.call_stack.pop() + 1
                    self.stack.append(ret)
                    continue


                elif op == 'PRINT_TOP':
                    if self.stack: print(f"RES: {lisp_str(self.stack.pop())}")

                elif op == 'HALT': break
            
            except Exception as e:
                print(f"Erro de Execução (VM): {e}"); break
            
            self.pc += 1

# ==========================================
# 5. INPUT INTELIGENTE
# ==========================================

def smart_input():
    text = ""; balance = 0; first = True
    while True:
        try:
            line = input("LISP> " if first else "....  ")
        except: sys.exit(0)
        
        # Remove comentários para contagem
        clean = line.split(';')[0]
        balance += clean.count('(') - clean.count(')')
        text += line + "\n"
        
        if balance == 0 and text.strip(): return text
        if balance < 0: print("Erro: Parênteses fechados demais."); text=""; balance=0; first=True
        first = False

if __name__ == "__main__":

    def lisp_str(val):
        if val is None:
            return 'nil'
        if isinstance(val, tuple):
            elems = []
            while isinstance(val, tuple):
                elems.append(lisp_str(val[0]))
                val = val[1]
            if val is not None:
                elems.append('. ' + lisp_str(val))
            return '(' + ' '.join(elems) + ')'
        return str(val)

    vm = VirtualMachine()
    gen_lbl = 0

    global_ast = []

    print("--- LISP INTERPRETER FINAL ---")
    
    while True:
        code = smart_input()
        if not code: continue
        
        ast = run_parser(code)
        if not ast:
            continue

        # guarda apenas defun
        for node in ast:
            if isinstance(node, DefunNode):
                global_ast.append(node)

        # código = defuns + expressão atual
        program = global_ast + [
            node for node in ast if not isinstance(node, DefunNode)
        ]

        gen = CodeGenerator()
        gen.label_counter = gen_lbl
        bytecode = gen.generate(program)


        gen_lbl = gen.label_counter

        vm.stack = []
        vm.call_stack = []
        vm.frames = [{}]
        vm.pc = 0

        vm.load_code(bytecode)
        vm.run()
        
