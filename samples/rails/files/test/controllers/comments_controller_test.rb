require "test_helper"

class CommentsControllerTest < ActionDispatch::IntegrationTest
  setup do
    @post = posts(:one)
  end

  test "should create comment" do
    assert_difference("@post.comments.count") do
      post post_comments_url(@post), params: { comment: { body: "Nice post" } }
    end
    assert_redirected_to post_url(@post)
  end

  test "should not create a blank comment" do
    assert_no_difference("Comment.count") do
      post post_comments_url(@post), params: { comment: { body: "" } }
    end
    assert_redirected_to post_url(@post)
    assert_equal "Comment can't be blank.", flash[:alert]
  end

  test "should destroy comment" do
    comment = comments(:one)
    assert_difference("Comment.count", -1) do
      delete post_comment_url(comment.post, comment)
    end
    assert_redirected_to post_url(comment.post)
  end

  test "the post page lists its comments and names the Ruby serving it" do
    get post_url(@post)
    assert_response :success
    assert_select "#comments li.comment", @post.comments.count
    assert_select "#ruby-engine code", RUBY_DESCRIPTION
  end
end
