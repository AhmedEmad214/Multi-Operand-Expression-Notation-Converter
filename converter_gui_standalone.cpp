#include <gtk/gtk.h>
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
    PREC_UNARY = 4,      // NEW: Unary operators have highest precedence
    PREC_POWER = 3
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
// 6. GUI CODE
// ==========================================

// Global converter instance
ConverterTree converter;

// Widget pointers
GtkWidget *input_entry;
GtkWidget *output_infix;
GtkWidget *output_postfix;
GtkWidget *output_prefix;
GtkWidget *status_label;
GtkWidget *radio_infix, *radio_postfix, *radio_prefix;

// Clear all output fields
void clear_outputs() {
    GtkTextBuffer *buffer;
    
    buffer = gtk_text_view_get_buffer(GTK_TEXT_VIEW(output_infix));
    gtk_text_buffer_set_text(buffer, "", -1);
    
    buffer = gtk_text_view_get_buffer(GTK_TEXT_VIEW(output_postfix));
    gtk_text_buffer_set_text(buffer, "", -1);
    
    buffer = gtk_text_view_get_buffer(GTK_TEXT_VIEW(output_prefix));
    gtk_text_buffer_set_text(buffer, "", -1);
    
    gtk_label_set_text(GTK_LABEL(status_label), "Ready");
}

// Convert button callback
void on_convert_clicked(GtkWidget *widget, gpointer data) {
    const gchar *input_text = gtk_entry_get_text(GTK_ENTRY(input_entry));
    std::string expression(input_text);
    
    if (expression.empty()) {
        gtk_label_set_text(GTK_LABEL(status_label), "Error: Please enter an expression");
        return;
    }
    
    clear_outputs();
    
    try {
        ExprNode* root = nullptr;
        std::string infix_result, postfix_result, prefix_result;
        
        // Determine input type
        if (gtk_toggle_button_get_active(GTK_TOGGLE_BUTTON(radio_infix))) {
            // Input is Infix
            root = converter.infixToTree(expression);
            infix_result = expression;
            postfix_result = converter.toPostfix(root);
            prefix_result = converter.toPrefix(root);
            
        } else if (gtk_toggle_button_get_active(GTK_TOGGLE_BUTTON(radio_postfix))) {
            // Input is Postfix
            root = converter.postfixToTree(expression);
            infix_result = converter.toInfix(root);
            postfix_result = expression;
            prefix_result = converter.toPrefix(root);
            
        } else if (gtk_toggle_button_get_active(GTK_TOGGLE_BUTTON(radio_prefix))) {
            // Input is Prefix
            root = converter.prefixToTree(expression);
            infix_result = converter.toInfix(root);
            postfix_result = converter.toPostfix(root);
            prefix_result = expression;
        }
        
        // Display results
        GtkTextBuffer *buffer;
        
        buffer = gtk_text_view_get_buffer(GTK_TEXT_VIEW(output_infix));
        gtk_text_buffer_set_text(buffer, infix_result.c_str(), -1);
        
        buffer = gtk_text_view_get_buffer(GTK_TEXT_VIEW(output_postfix));
        gtk_text_buffer_set_text(buffer, postfix_result.c_str(), -1);
        
        buffer = gtk_text_view_get_buffer(GTK_TEXT_VIEW(output_prefix));
        gtk_text_buffer_set_text(buffer, prefix_result.c_str(), -1);
        
        gtk_label_set_text(GTK_LABEL(status_label), "✓ Conversion successful!");
        
        delete root;
        
    } catch (const std::exception& e) {
        std::string error_msg = "Error: ";
        error_msg += e.what();
        gtk_label_set_text(GTK_LABEL(status_label), error_msg.c_str());
    }
}

// Clear button callback
void on_clear_clicked(GtkWidget *widget, gpointer data) {
    gtk_entry_set_text(GTK_ENTRY(input_entry), "");
    clear_outputs();
}

// Create the GUI
void activate(GtkApplication *app, gpointer user_data) {
    GtkWidget *window;
    GtkWidget *main_box;
    GtkWidget *input_box, *radio_box, *button_box, *output_box;
    GtkWidget *label;
    GtkWidget *convert_button, *clear_button;
    GtkWidget *scrolled_window;
    
    // Create main window
    window = gtk_application_window_new(app);
    gtk_window_set_title(GTK_WINDOW(window), "Expression Notation Converter - With Unary Support");
    gtk_window_set_default_size(GTK_WINDOW(window), 750, 550);
    gtk_container_set_border_width(GTK_CONTAINER(window), 15);
    
    // Main vertical box
    main_box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 10);
    gtk_container_add(GTK_CONTAINER(window), main_box);
    
    // Title label
    label = gtk_label_new(NULL);
    gtk_label_set_markup(GTK_LABEL(label), "<span size='x-large' weight='bold'>Expression Notation Converter</span>\n<span size='small'>(Now with Unary Operator Support!)</span>");
    gtk_box_pack_start(GTK_BOX(main_box), label, FALSE, FALSE, 5);
    
    // Separator
    gtk_box_pack_start(GTK_BOX(main_box), gtk_separator_new(GTK_ORIENTATION_HORIZONTAL), FALSE, FALSE, 5);
    
    // Input section
    label = gtk_label_new(NULL);
    gtk_label_set_markup(GTK_LABEL(label), "<b>Input Expression:</b>");
    gtk_widget_set_halign(label, GTK_ALIGN_START);
    gtk_box_pack_start(GTK_BOX(main_box), label, FALSE, FALSE, 0);
    
    input_entry = gtk_entry_new();
    gtk_entry_set_placeholder_text(GTK_ENTRY(input_entry), "Try: -A+B  or  (-5)*3  or  -(A+B)");
    gtk_box_pack_start(GTK_BOX(main_box), input_entry, FALSE, FALSE, 0);
    
    // Radio buttons for input type
    label = gtk_label_new(NULL);
    gtk_label_set_markup(GTK_LABEL(label), "<b>Input Type:</b>");
    gtk_widget_set_halign(label, GTK_ALIGN_START);
    gtk_box_pack_start(GTK_BOX(main_box), label, FALSE, FALSE, 5);
    
    radio_box = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 15);
    gtk_box_pack_start(GTK_BOX(main_box), radio_box, FALSE, FALSE, 0);
    
    radio_infix = gtk_radio_button_new_with_label(NULL, "Infix (e.g., -A+B)");
    gtk_toggle_button_set_active(GTK_TOGGLE_BUTTON(radio_infix), TRUE);
    gtk_box_pack_start(GTK_BOX(radio_box), radio_infix, FALSE, FALSE, 0);
    
    radio_postfix = gtk_radio_button_new_with_label_from_widget(
        GTK_RADIO_BUTTON(radio_infix), "Postfix (e.g., A ~ B +)");
    gtk_box_pack_start(GTK_BOX(radio_box), radio_postfix, FALSE, FALSE, 0);
    
    radio_prefix = gtk_radio_button_new_with_label_from_widget(
        GTK_RADIO_BUTTON(radio_infix), "Prefix (e.g., + ~ A B)");
    gtk_box_pack_start(GTK_BOX(radio_box), radio_prefix, FALSE, FALSE, 0);
    
    // Buttons
    button_box = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 10);
    gtk_box_pack_start(GTK_BOX(main_box), button_box, FALSE, FALSE, 5);
    
    convert_button = gtk_button_new_with_label("Convert");
    gtk_widget_set_size_request(convert_button, 120, 35);
    g_signal_connect(convert_button, "clicked", G_CALLBACK(on_convert_clicked), NULL);
    gtk_box_pack_start(GTK_BOX(button_box), convert_button, FALSE, FALSE, 0);
    
    clear_button = gtk_button_new_with_label("Clear");
    gtk_widget_set_size_request(clear_button, 120, 35);
    g_signal_connect(clear_button, "clicked", G_CALLBACK(on_clear_clicked), NULL);
    gtk_box_pack_start(GTK_BOX(button_box), clear_button, FALSE, FALSE, 0);
    
    // Separator
    gtk_box_pack_start(GTK_BOX(main_box), gtk_separator_new(GTK_ORIENTATION_HORIZONTAL), FALSE, FALSE, 5);
    
    // Output section
    label = gtk_label_new(NULL);
    gtk_label_set_markup(GTK_LABEL(label), "<b>Results:</b> <span size='small'>(~ means unary minus, # means unary plus)</span>");
    gtk_widget_set_halign(label, GTK_ALIGN_START);
    gtk_box_pack_start(GTK_BOX(main_box), label, FALSE, FALSE, 5);
    
    output_box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 8);
    gtk_box_pack_start(GTK_BOX(main_box), output_box, TRUE, TRUE, 0);
    
    // Infix output
    label = gtk_label_new("Infix:");
    gtk_widget_set_halign(label, GTK_ALIGN_START);
    gtk_box_pack_start(GTK_BOX(output_box), label, FALSE, FALSE, 0);
    
    scrolled_window = gtk_scrolled_window_new(NULL, NULL);
    gtk_scrolled_window_set_policy(GTK_SCROLLED_WINDOW(scrolled_window),
                                   GTK_POLICY_AUTOMATIC, GTK_POLICY_AUTOMATIC);
    gtk_widget_set_size_request(scrolled_window, -1, 60);
    output_infix = gtk_text_view_new();
    gtk_text_view_set_editable(GTK_TEXT_VIEW(output_infix), FALSE);
    gtk_text_view_set_wrap_mode(GTK_TEXT_VIEW(output_infix), GTK_WRAP_WORD);
    gtk_container_add(GTK_CONTAINER(scrolled_window), output_infix);
    gtk_box_pack_start(GTK_BOX(output_box), scrolled_window, TRUE, TRUE, 0);
    
    // Postfix output
    label = gtk_label_new("Postfix:");
    gtk_widget_set_halign(label, GTK_ALIGN_START);
    gtk_box_pack_start(GTK_BOX(output_box), label, FALSE, FALSE, 0);
    
    scrolled_window = gtk_scrolled_window_new(NULL, NULL);
    gtk_scrolled_window_set_policy(GTK_SCROLLED_WINDOW(scrolled_window),
                                   GTK_POLICY_AUTOMATIC, GTK_POLICY_AUTOMATIC);
    gtk_widget_set_size_request(scrolled_window, -1, 60);
    output_postfix = gtk_text_view_new();
    gtk_text_view_set_editable(GTK_TEXT_VIEW(output_postfix), FALSE);
    gtk_text_view_set_wrap_mode(GTK_TEXT_VIEW(output_postfix), GTK_WRAP_WORD);
    gtk_container_add(GTK_CONTAINER(scrolled_window), output_postfix);
    gtk_box_pack_start(GTK_BOX(output_box), scrolled_window, TRUE, TRUE, 0);
    
    // Prefix output
    label = gtk_label_new("Prefix:");
    gtk_widget_set_halign(label, GTK_ALIGN_START);
    gtk_box_pack_start(GTK_BOX(output_box), label, FALSE, FALSE, 0);
    
    scrolled_window = gtk_scrolled_window_new(NULL, NULL);
    gtk_scrolled_window_set_policy(GTK_SCROLLED_WINDOW(scrolled_window),
                                   GTK_POLICY_AUTOMATIC, GTK_POLICY_AUTOMATIC);
    gtk_widget_set_size_request(scrolled_window, -1, 60);
    output_prefix = gtk_text_view_new();
    gtk_text_view_set_editable(GTK_TEXT_VIEW(output_prefix), FALSE);
    gtk_text_view_set_wrap_mode(GTK_TEXT_VIEW(output_prefix), GTK_WRAP_WORD);
    gtk_container_add(GTK_CONTAINER(scrolled_window), output_prefix);
    gtk_box_pack_start(GTK_BOX(output_box), scrolled_window, TRUE, TRUE, 0);
    
    // Status bar
    status_label = gtk_label_new("Ready");
    gtk_widget_set_halign(status_label, GTK_ALIGN_START);
    gtk_box_pack_start(GTK_BOX(main_box), status_label, FALSE, FALSE, 5);
    
    gtk_widget_show_all(window);
}

int main(int argc, char **argv) {
    GtkApplication *app;
    int status;
    
    app = gtk_application_new("com.converter.notation", G_APPLICATION_FLAGS_NONE);
    g_signal_connect(app, "activate", G_CALLBACK(activate), NULL);
    status = g_application_run(G_APPLICATION(app), argc, argv);
    g_object_unref(app);
    
    return status;
}