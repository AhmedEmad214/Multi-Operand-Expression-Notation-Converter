#include <iostream>
#include <string>
#include <stdexcept>
#include <algorithm>
#include <sstream>

using namespace std;

// ==========================================
// 1. Utilities
// ==========================================

enum Precedence {
    PREC_NONE = -1,
    PREC_ADD_SUB = 1,
    PREC_MUL_DIV = 2,
    PREC_POWER = 3,
    PREC_UNARY = 4      // Unary operators have highest precedence
};

bool isOperator(char c) {
    return (c == '+' || c == '-' || c == '*' || c == '/' || c == '^');
}

bool isUnaryOperator(char c) {
    return (c == '~' || c == '#');  // ~ for unary minus, # for unary plus
}

bool isAlphanumeric(char c) {
    return (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c == '.');
}

int getPrecedence(char c) {
    if (c == '~' || c == '#') return PREC_UNARY;  // Unary operators
    if (c == '^') return PREC_POWER;
    if (c == '*' || c == '/') return PREC_MUL_DIV;
    if (c == '+' || c == '-') return PREC_ADD_SUB;
    return PREC_NONE;
}

void append(string& result, const string& token) {
    if (token.empty()) return;
    if (!result.empty() && result.back() != ' ') {
        result += " ";
    }
    result += token;
}

// ==========================================
// 2. Expression Tree
// ==========================================

struct ExprNode {
    string value;
    ExprNode* left;
    ExprNode* right;

    ExprNode(const string& val) : value(val), left(nullptr), right(nullptr) {}
    ~ExprNode() { delete left; delete right; }
};

// ==========================================
// 3. Stack (for temporary tree building)
// ==========================================

template <typename T>
struct Node {
    T data;
    Node* next;
    Node(const T& val) : data(val), next(nullptr) {}
};

template <typename T>
class CustomStack {
private:
    Node<T>* topNode;
    size_t count;
public:
    CustomStack() : topNode(nullptr), count(0) {}
    ~CustomStack() { while (!isEmpty()) pop(); }

    void push(const T& val) { 
        Node<T>* n = new Node<T>(val); 
        n->next = topNode; 
        topNode = n; 
        ++count;
    }

    void pop() {
        if (isEmpty()) throw runtime_error("Stack underflow");
        Node<T>* temp = topNode; 
        topNode = topNode->next; 
        delete temp; 
        --count;
    }

    T top() const {
        if (isEmpty()) throw runtime_error("Stack empty");
        return topNode->data;
    }

    bool isEmpty() const { return topNode == nullptr; }
    size_t size() const { return count; }
};

// ==========================================
// 4. Base Converter (for validated infix->postfix)
// ==========================================

class Converter {
public:
    string infixToPostfix(const string& infix) {
        CustomStack<char> s;
        string postfix;
        bool expectOperand = true;

        for (size_t i = 0; i < infix.length(); i++) {
            char c = infix[i];
            if (c == ' ') continue;

            if (isAlphanumeric(c)) {
                if (!expectOperand) throw runtime_error("Missing operator between operands");
                string token;
                int dotCount = 0;
                while (i < infix.length() && isAlphanumeric(infix[i])) {
                    if (infix[i] == '.' && ++dotCount > 1) throw runtime_error("Invalid number format");
                    token += infix[i++];
                }
                --i;
                append(postfix, token);
                expectOperand = false;
            }
            else if (c == '(') { 
                s.push(c); 
                expectOperand = true; 
            }
            else if (c == ')') {
                if (expectOperand) throw runtime_error("Unexpected ')'");
                while (!s.isEmpty() && s.top() != '(') { 
                    append(postfix, string(1, s.top())); 
                    s.pop(); 
                }
                if (s.isEmpty()) throw runtime_error("Mismatched parentheses");
                s.pop();
                expectOperand = false;
            }
            else if (isOperator(c)) {
                // Check if this is a unary operator
                if (expectOperand && (c == '-' || c == '+')) {
                    // This is a unary operator
                    char unaryOp = (c == '-') ? '~' : '#';  // Convert to unary symbol
                    s.push(unaryOp);
                    expectOperand = true;  // Still expecting operand after unary
                } else if (expectOperand) {
                    throw runtime_error(string("Unexpected operator '") + c + "'");
                } else {
                    // Binary operator
                    while (!s.isEmpty() && s.top() != '(' &&
                           ((c == '^' && getPrecedence(c) < getPrecedence(s.top())) ||
                            (c != '^' && getPrecedence(c) <= getPrecedence(s.top())))) {
                        append(postfix, string(1, s.top())); 
                        s.pop();
                    }
                    s.push(c); 
                    expectOperand = true;
                }
            }
            else { throw runtime_error(string("Invalid character: '") + c + "'"); }
        }

        if (expectOperand) throw runtime_error("Expression ends with operator");
        while (!s.isEmpty()) {
            if (s.top() == '(' || s.top() == ')') throw runtime_error("Mismatched parentheses");
            append(postfix, string(1, s.top())); 
            s.pop();
        }

        return postfix;
    }
};

// ==========================================
// 5. Expression Tree Converter
// ==========================================

class ConverterTree {
public:
    ExprNode* postfixToTree(const string& postfix) {
        CustomStack<ExprNode*> s;
        for (size_t i = 0; i < postfix.length(); i++) {
            char c = postfix[i];
            if (c == ' ') continue;

            if (isAlphanumeric(c)) {
                string token;
                while (i < postfix.length() && isAlphanumeric(postfix[i])) token += postfix[i++];
                --i;
                s.push(new ExprNode(token));
            }
            else if (isUnaryOperator(c)) {
                // Unary operator - only needs ONE operand
                if (s.size() < 1) throw runtime_error("Malformed postfix - unary operator needs operand");
                ExprNode* operand = s.top(); s.pop();
                ExprNode* node = new ExprNode(string(1, c));
                node->left = operand;  // Unary operators only have left child
                node->right = nullptr;
                s.push(node);
            }
            else if (isOperator(c)) {
                // Binary operator - needs TWO operands
                if (s.size() < 2) throw runtime_error("Malformed postfix");
                ExprNode* right = s.top(); s.pop();
                ExprNode* left  = s.top(); s.pop();
                ExprNode* node = new ExprNode(string(1,c));
                node->left = left;
                node->right = right;
                s.push(node);
            } else throw runtime_error(string("Invalid character in postfix: '") + c + "'");
        }
        if (s.size() != 1) throw runtime_error("Malformed postfix");
        return s.top();
    }

    ExprNode* prefixToTree(const string& prefix) {
        CustomStack<ExprNode*> s;
        for (int i = static_cast<int>(prefix.length())-1; i >= 0; i--) {
            char c = prefix[i];
            if (c == ' ') continue;

            if (isAlphanumeric(c)) {
                string token;
                while (i >= 0 && isAlphanumeric(prefix[i])) token = prefix[i--] + token;
                i++;
                s.push(new ExprNode(token));
            }
            else if (isUnaryOperator(c)) {
                // Unary operator - only needs ONE operand
                if (s.size() < 1) throw runtime_error("Malformed prefix - unary operator needs operand");
                ExprNode* operand = s.top(); s.pop();
                ExprNode* node = new ExprNode(string(1, c));
                node->left = operand;  // Unary operators only have left child
                node->right = nullptr;
                s.push(node);
            }
            else if (isOperator(c)) {
                // Binary operator - needs TWO operands
                if (s.size() < 2) throw runtime_error("Malformed prefix");
                ExprNode* left = s.top(); s.pop();
                ExprNode* right = s.top(); s.pop();
                ExprNode* node = new ExprNode(string(1,c));
                node->left = left;
                node->right = right;
                s.push(node);
            } else throw runtime_error(string("Invalid character in prefix: '") + c + "'");
        }
        if (s.size() != 1) throw runtime_error("Malformed prefix");
        return s.top();
    }

    ExprNode* infixToTree(const string& infix) {
        string postfix = Converter().infixToPostfix(infix);
        return postfixToTree(postfix);
    }

    // Traversals
    string toInfix(ExprNode* root) {
        if (!root) return "";
        if (!root->left && !root->right) return root->value;
        
        // Handle unary operators
        if (root->right == nullptr && root->left != nullptr) {
            string op = (root->value == "~") ? "-" : "+";
            return "(" + op + toInfix(root->left) + ")";
        }
        
        // Binary operators
        return "(" + toInfix(root->left) + " " + root->value + " " + toInfix(root->right) + ")";
    }

    string toPostfix(ExprNode* root) {
        if (!root) return "";
        if (!root->left && !root->right) return root->value;
        
        string res;
        // Handle unary operators
        if (root->right == nullptr && root->left != nullptr) {
            append(res, toPostfix(root->left));
            append(res, root->value);
            return res;
        }
        
        // Binary operators
        append(res, toPostfix(root->left));
        append(res, toPostfix(root->right));
        append(res, root->value);
        return res;
    }

    string toPrefix(ExprNode* root) {
        if (!root) return "";
        if (!root->left && !root->right) return root->value;
        
        string res;
        append(res, root->value);
        
        // Handle unary operators
        if (root->right == nullptr && root->left != nullptr) {
            append(res, toPrefix(root->left));
            return res;
        }
        
        // Binary operators
        append(res, toPrefix(root->left));
        append(res, toPrefix(root->right));
        return res;
    }
};

// ==========================================
// 6. Diagnostics
// ==========================================

void runDiagnostics() {
    ConverterTree conv;
    int passed = 0;
    int total = 0;

    cout << "\n========================================";
    cout << "\n    FULL SYSTEM INTEGRITY CHECK";
    cout << "\n    (WITH UNARY OPERATOR SUPPORT)";
    cout << "\n========================================\n";

    // ---------------------------------------------------------
    // SECTION 1: POSITIVE TESTS (Valid Inputs)
    // ---------------------------------------------------------
    struct ValidTestCase {
        string input;
        string expectedPostfix;
        string name;
    };

    ValidTestCase validTests[] = {
        // Original tests
        {"A+B",             "A B +",             "Basic Addition"},
        {"A+B*C",           "A B C * +",         "Precedence (* > +)"},
        {"(A+B)*C",         "A B + C *",         "Parentheses"},
        {"A^B^C",           "A B C ^ ^",         "Right Associativity (^)"},
        {"A-B-C",           "A B - C -",         "Left Associativity (-)"},
        {"10.5 + 20.1",     "10.5 20.1 +",       "Decimal Numbers"},
        {"Alpha + Beta",    "Alpha Beta +",      "Multi-char Variables"},
        
        // NEW: Unary operator tests
        {"-A",              "A ~",               "Unary Minus (Simple)"},
        {"+A",              "A #",               "Unary Plus (Simple)"},
        {"-A+B",            "A ~ B +",           "Unary Minus with Addition"},
        {"A+-B",            "A B ~ +",           "Addition with Unary Minus"},
        {"-(A+B)",          "A B + ~",           "Negation of Expression"},
        {"(-A)+B",          "A ~ B +",           "Negation in Parentheses"},
        {"-A*B",            "A ~ B *",           "Unary with Multiplication"},
        {"(-5)*3",          "5 ~ 3 *",           "Negative Number Times Positive"},
        {"--A",             "A ~ ~",             "Double Negation"},
        {"-A+B*C",          "A ~ B C * +",       "Complex with Unary"},
        {"A/(-B+C)",        "A B ~ C + /",       "Division with Negation"},
    };

    cout << "\n[+] TESTING VALID INPUTS (Functionality)...\n";

    for (const auto& test : validTests) {
        total++;
        bool currentPass = true;
        try {
            // 1. Build Tree from Infix
            ExprNode* root = conv.infixToTree(test.input);
            
            // 2. Verify Postfix Logic
            string generatedPostfix = conv.toPostfix(root);
            if (generatedPostfix != test.expectedPostfix) {
                cout << " [FAIL] " << test.name << "\n";
                cout << "   Input: " << test.input << "\n";
                cout << "   Exp: " << test.expectedPostfix << "\n";
                cout << "   Got: " << generatedPostfix << "\n";
                currentPass = false;
            }

            // 3. Tree Round-Trip Integrity (Postfix -> Tree -> Postfix)
            ExprNode* rebuiltTree = conv.postfixToTree(generatedPostfix);
            string rebuiltPostfix = conv.toPostfix(rebuiltTree);
            if (rebuiltPostfix != test.expectedPostfix) {
                cout << " [FAIL] " << test.name << " (Tree Integrity Lost)\n";
                currentPass = false;
            }
            
            delete root;
            delete rebuiltTree;

        } catch (const exception& e) {
            cout << " [CRASH] " << test.name << " threw unexpected: " << e.what() << "\n";
            currentPass = false;
        }

        if (currentPass) {
            passed++;
            cout << " [PASS] " << test.name << "\n";
        }
    }

    // ---------------------------------------------------------
    // SECTION 2: NEGATIVE TESTS (Invalid Inputs)
    // ---------------------------------------------------------
    string invalidTests[][2] = {
        {"((A+B)",      "Mismatched Parentheses"},
        {"A+B)",        "Unexpected ')'"},
        {"A + * B",     "Missing operand between operators"},
        {"*",           "Expression starts with operator"},
        {"A +",         "Expression ends with operator"},
        {"A B",         "Missing operator"},
        {"10.5.5 + A",  "Invalid number format (double dots)"},
        {"()",          "Empty Parentheses"},
        {"",            "Empty String"}
    };

    cout << "\n[+] TESTING INVALID INPUTS (Error Handling)...\n";

    for (const auto& row : invalidTests) {
        total++;
        string badInput = row[0];
        string reason = row[1];
        
        try {
            ExprNode* root = conv.infixToTree(badInput);
            cout << " [FAIL] Accepted invalid input: \"" << badInput << "\"\n";
            cout << "        Reason it should fail: " << reason << "\n";
            delete root;
        } catch (const runtime_error& e) {
            passed++;
            cout << " [PASS] Rejected \"" << badInput << "\" -> Caught: " << e.what() << "\n";
        } catch (...) {
             cout << " [FAIL] Crashed with unknown error on \"" << badInput << "\"\n";
        }
    }

    // ---------------------------------------------------------
    // SECTION 3: EDGE CASES
    // ---------------------------------------------------------
    cout << "\n[+] TESTING EDGE CASES...\n";
    
    // Test 1: Single Token
    total++;
    try {
        ExprNode* root = conv.infixToTree("Single");
        if (conv.toPostfix(root) == "Single") {
             cout << " [PASS] Single Token\n"; passed++; 
        } else cout << " [FAIL] Single Token\n";
        delete root;
    } catch(...) { cout << " [FAIL] Single Token Crashed\n"; }

    // Test 2: Whitespace Chaos
    total++;
    try {
        ExprNode* root = conv.infixToTree("  A   +    B  ");
        if (conv.toPostfix(root) == "A B +") {
             cout << " [PASS] Whitespace Handling\n"; passed++; 
        } else cout << " [FAIL] Whitespace Handling\n";
        delete root;
    } catch(...) { cout << " [FAIL] Whitespace Crashed\n"; }

    // Test 3: Unary with Whitespace
    total++;
    try {
        ExprNode* root = conv.infixToTree("  -  A   +    B  ");
        if (conv.toPostfix(root) == "A ~ B +") {
             cout << " [PASS] Unary with Whitespace\n"; passed++; 
        } else cout << " [FAIL] Unary with Whitespace\n";
        delete root;
    } catch(...) { cout << " [FAIL] Unary with Whitespace Crashed\n"; }


    cout << "\n----------------------------------------";
    cout << "\nFINAL RESULT: " << passed << "/" << total << " Tests Passed.";
    if (passed == total) {
        cout << "\n>>> CODE IS 100% ROBUST AND FUNCTIONAL <<<\n";
    } else {
        cout << "\n>>> CODE HAS VULNERABILITIES <<<\n";
    }
    cout << "----------------------------------------\n";
}

// ==========================================
// 7. Interactive CLI
// ==========================================

int main() {
    ConverterTree conv;
    int choice;
    string expression;
    string dummy;

    while (true) {
        cout << "\n===============================";
        cout << "\n Multi-Token Notation Converter";
        cout << "\n   (With Unary Support!)";
        cout << "\n===============================";
        cout << "\n1. Input Infix";
        cout << "\n2. Input Postfix (use ~ for unary -, # for unary +)";
        cout << "\n3. Input Prefix (use ~ for unary -, # for unary +)";
        cout << "\n4. Run Diagnostics";
        cout << "\n5. Exit";
        cout << "\nEnter your choice: ";
        
        if (!(cin >> choice)) { cout << "Invalid input. Exiting.\n"; break; }
        getline(cin, dummy);

        if (choice == 5) break;
        if (choice == 4) { runDiagnostics(); continue; }

        if (choice >= 1 && choice <= 3) {
            if (choice == 1) {
                cout << "Enter infix expression (e.g., -A+B, -(A+B), (-5)*3): ";
            } else if (choice == 2) {
                cout << "Enter postfix expression (use ~ for unary minus, # for unary plus): ";
            } else {
                cout << "Enter prefix expression (use ~ for unary minus, # for unary plus): ";
            }
            getline(cin, expression);

            try {
                ExprNode* root = nullptr;

                switch (choice) {
                    case 1:
                        root = conv.infixToTree(expression);
                        cout << "Postfix: " << conv.toPostfix(root) << "\n";
                        cout << "Prefix:  " << conv.toPrefix(root) << "\n";
                        break;
                    case 2:
                        root = conv.postfixToTree(expression);
                        cout << "Infix:   " << conv.toInfix(root) << "\n";
                        cout << "Prefix:  " << conv.toPrefix(root) << "\n";
                        break;
                    case 3:
                        root = conv.prefixToTree(expression);
                        cout << "Infix:   " << conv.toInfix(root) << "\n";
                        cout << "Postfix: " << conv.toPostfix(root) << "\n";
                        break;
                }
                delete root;
            } catch (exception& e) {
                cout << "Runtime error: " << e.what() << "\n";
            }
        } else cout << "Invalid Choice.\n";
    }

    cout << "Thank you for using the converter!\n";
    return 0;
}
